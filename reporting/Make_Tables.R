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
# Make_Tables.R
# Produces a Word document of summary tables for HCUP AFF injury analysis.
#
# Table generation is OPTIONAL and SELECTABLE:
#   - master on/off: EXPORT_TABLES in config.R (checked by the pipeline)
#   - which tables : the `tables=` argument of export_tables(), or the optional
#                    TABLES_TO_EXPORT vector in config.R. Default = all.
#   Call export_tables() standalone on any saved analytic data frame, too.
#
# Determination and sector come from the crosswalk (casedetermine), via the
# xwalk_* variables added in FlagMe.R. There is no secondary occupational score.
#
# Table registry (names used in `tables=` / TABLES_TO_EXPORT):
#   determination -- confirmed/suspected by sector (crosswalk determination)
#   identification-- AFF case counts by sector + determination
#   by_year       -- cases by year
#   iss_dist      -- ISS distribution
#   iss_sector    -- ISS by sector
#   cost_sector   -- charges by sector (2022 dollars)
#   cost_year     -- charge trend by year
#   mechanism     -- severity + charges by mechanism
#   demographics  -- demographics by sector
#   encounter     -- encounter type distribution
#
# Dependencies: officer, flextable, dplyr
# =============================================================================

library(officer)
library(flextable)
library(dplyr)


# -----------------------------------------------------------------------------
# make_flextable()  -- generic tibble -> styled flextable (unchanged)
# -----------------------------------------------------------------------------
make_flextable <- function(df, caption = NULL,
                           font_name  = "Times New Roman",
                           font_size  = 10,
                           max_width  = 6.5) {
  
  # Global caption toggle. Set SHOW_TABLE_CAPTIONS <- FALSE in config.R (or
  # options(aff.table.captions = FALSE)) to suppress the explanatory captions
  # on ALL tables -- every table routes through here, including the Peterson
  # tables. Defaults to 'on' (TRUE).
  
  show_caps <- if (exists("SHOW_TABLE_CAPTIONS")) isTRUE(SHOW_TABLE_CAPTIONS)
  else getOption("aff.table.captions", TRUE)
  if (!show_caps) caption <- NULL
  
  ft <- flextable(df) %>%
    font(fontname = font_name, part = "all") %>%
    fontsize(size = font_size, part = "all") %>%
    fontsize(size = font_size, part = "header") %>%
    bold(part = "header") %>%
    bold(part = "body", bold = FALSE) %>%
    align(align = "center", part = "header") %>%
    align(align = "left",   part = "body") %>%
    padding(padding.top = 2, padding.bottom = 2,
            padding.left = 4, padding.right = 4, part = "all") %>%
    fit_to_width(max_width = max_width) %>%
    border_outer(part = "all", fp_border(color = "grey60", width = 0.5)) %>%
    border_inner_h(part = "all", fp_border(color = "grey80", width = 0.3))
  
  if (!is.null(caption)) {
    ft <- ft %>%
      add_footer_lines(caption) %>%
      font(fontname = font_name, part = "footer") %>%
      fontsize(size = font_size - 1, part = "footer") %>%
      color(color = "grey40", part = "footer")
  }
  ft
}


# -----------------------------------------------------------------------------
# make_determination_table()
# Crosswalk case determination (confirmed/suspected) by sector.
# Replaces the retired Table 0 (occ_score vs human-review comparison). The
# "All sectors" row is this state's confirmed/suspected count -- the per-state
# figure requested for the cross-state determination table.
# -----------------------------------------------------------------------------
make_determination_table <- function(df, state, year_range, YEARS) {
  
  d <- df %>% filter(AYEAR %in% YEARS, flag_target == 1)
  
  by_sector <- d %>%
    group_by(Sector = sector_label) %>%
    summarise(
      Confirmed = sum(xwalk_confirmed == 1, na.rm = TRUE),
      Suspected = sum(xwalk_suspected == 1, na.rm = TRUE),
      Total     = n(),
      .groups = "drop"
    ) %>%
    filter(Total > 0) %>%
    mutate(Sector = as.character(Sector))
  
  overall <- tibble(
    Sector    = "All sectors",
    Confirmed = sum(d$xwalk_confirmed == 1, na.rm = TRUE),
    Suspected = sum(d$xwalk_suspected == 1, na.rm = TRUE),
    Total     = nrow(d)
  )
  
  bind_rows(by_sector, overall) %>%
    mutate(`% Confirmed` = round(100 * Confirmed / Total, 1)) %>%
    make_flextable(
      caption = paste0(
        state, " HCUP SEDD ", year_range, ". Case determination is the ",
        "crosswalk's own classification (casedetermine): confirmed = ",
        "\"1: true case\", suspected = \"2: ... suspected\". Reported directly; ",
        "no secondary scoring is applied."
      )
    ) %>%
    bold(i = nrow(by_sector) + 1, part = "body")   # bold the "All sectors" row
}


# -----------------------------------------------------------------------------
# make_t1()  -- AFF case identification summary (sector + determination)
# -----------------------------------------------------------------------------
make_t1 <- function(df, state, year_range, YEARS) {
  df %>%
    filter(AYEAR %in% YEARS) %>%
    summarise(
      `Total AFF records`  = n(),
      `Agriculture`        = sum(xwalk_ag,       na.rm = TRUE),
      `Fishing`            = sum(xwalk_fishing,  na.rm = TRUE),
      `Forestry`           = sum(xwalk_forestry, na.rm = TRUE),
      `Confirmed`          = sum(xwalk_confirmed == 1, na.rm = TRUE),
      `Suspected`          = sum(xwalk_suspected == 1, na.rm = TRUE),
      `Total determined`   = sum(flag_target,    na.rm = TRUE)
    ) %>%
    make_flextable(
      caption = paste0(
        "AFF cases identified by the ICD-10-CM to OIICS crosswalk. Sector and ",
        "determination (confirmed/suspected) are read from the crosswalk's case ",
        "determination (casedetermine). ", state, " SEDD ", year_range, ". ",
        "Forestry is identified only weakly in ED data (no distinct occupational ",
        "forestry mechanism code; forest location has low specificity) and should ",
        "be read as exploratory."
      )
    )
}


# -----------------------------------------------------------------------------
# make_t2()  -- AFF cases by year
# -----------------------------------------------------------------------------
make_t2 <- function(df, state, year_range, YEARS) {
  df %>%
    filter(AYEAR %in% YEARS) %>%
    group_by(Year = AYEAR) %>%
    summarise(
      `Total AFF`    = n(),
      `Agriculture`  = sum(xwalk_ag,       na.rm = TRUE),
      `Fishing`      = sum(xwalk_fishing,  na.rm = TRUE),
      `Forestry`     = sum(xwalk_forestry, na.rm = TRUE),
      `Confirmed`    = sum(xwalk_confirmed == 1, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    make_flextable(
      caption = "2020 decline reflects reduced ED utilization during COVID-19."
    )
}


# -----------------------------------------------------------------------------
# make_t4()  -- ISS distribution  (unchanged; uses flag_target/riss/...)
# -----------------------------------------------------------------------------
make_t4 <- function(df, state, year_range, YEARS) {
  df %>%
    filter(flag_target == 1, !is.na(riss), AYEAR %in% YEARS) %>%
    summarise(
      N                       = n(),
      `Valid ISS`             = sum(riss > 0),
      `Mean ISS`              = round(mean(riss,   na.rm = TRUE), 1),
      `Median ISS`            = round(median(riss, na.rm = TRUE), 1),
      `Mean NISS`             = round(mean(niss,   na.rm = TRUE), 1),
      `Mean MaxAIS`           = round(mean(maxais, na.rm = TRUE), 2),
      `% Minor (ISS 1-8)`     = round(mean(riss <= 8  & riss > 0,  na.rm = TRUE) * 100, 1),
      `% Moderate (ISS 9-15)` = round(mean(riss > 8  & riss <= 15, na.rm = TRUE) * 100, 1),
      `% Serious (ISS 16-24)` = round(mean(riss > 15 & riss <= 24, na.rm = TRUE) * 100, 1),
      `% Severe (ISS 25+)`    = round(mean(riss > 24,              na.rm = TRUE) * 100, 1)
    ) %>%
    make_flextable(
      caption = paste0(
        "ISS computed using icdpicr2. NISS = New Injury Severity Score. ",
        "MaxAIS = Maximum Abbreviated Injury Scale score. Severity: Minor 1-8, ",
        "Moderate 9-15, Serious 16-24, Severe 25+."
      )
    )
}


# -----------------------------------------------------------------------------
# make_t5()  -- ISS by sector  (unchanged)
# -----------------------------------------------------------------------------
make_t5 <- function(df, state, year_range, YEARS) {
  df %>%
    filter(flag_target == 1, !is.na(riss), AYEAR %in% YEARS,
           sector_label %in% c("Agriculture", "Fishing")) %>%
    group_by(Sector = sector_label) %>%
    summarise(
      N               = n(),
      `Mean ISS`      = round(mean(riss,      na.rm = TRUE), 1),
      `Median ISS`    = round(median(riss,    na.rm = TRUE), 1),
      `Mean MaxAIS`   = round(mean(maxais,    na.rm = TRUE), 2),
      `% Severe`      = round(mean(riss > 15, na.rm = TRUE) * 100, 1),
      `Mean PmortTQP` = round(mean(PmortTQP,  na.rm = TRUE), 4),
      .groups = "drop"
    ) %>%
    make_flextable(
      caption = paste0(
        "PmortTQP = predicted mortality from Trauma Quality Program model. ",
        "Forestry excluded due to insufficient sample size."
      )
    )
}


# -----------------------------------------------------------------------------
# make_t6()  -- charges by sector  (unchanged)
# -----------------------------------------------------------------------------
make_t6 <- function(df, state, year_range, YEARS) {
  if (!"TOTCHG_2022" %in% names(df)) {
    message("  charges by sector: no charge data for ", state, " -- skipping")
    return(tibble(Note = paste("ED charge data not available for", state)) %>% make_flextable())
  }
  df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022), AYEAR %in% YEARS,
           sector_label %in% c("Agriculture", "Fishing")) %>%
    group_by(Sector = sector_label) %>%
    summarise(
      N                 = n(),
      `Mean ($)`        = format(round(mean(TOTCHG_2022),           0), big.mark = ","),
      `Median ($)`      = format(round(median(TOTCHG_2022),         0), big.mark = ","),
      `25th pctile ($)` = format(round(quantile(TOTCHG_2022, 0.25), 0), big.mark = ","),
      `75th pctile ($)` = format(round(quantile(TOTCHG_2022, 0.75), 0), big.mark = ","),
      `95th pctile ($)` = format(round(quantile(TOTCHG_2022, 0.95), 0), big.mark = ","),
      `Total ($)`       = format(round(sum(TOTCHG_2022, na.rm = TRUE), 0), big.mark = ","),
      .groups = "drop"
    ) %>%
    make_flextable(
      caption = paste0(
        "Charges are billed hospital charges, not actual costs. Inflation-",
        "adjusted to 2022 dollars using BLS medical-care-services CPI (CUUR0000SAM2)."
      )
    )
}


# -----------------------------------------------------------------------------
# make_t7()  -- charge trend by year  (unchanged)
# -----------------------------------------------------------------------------
make_t7 <- function(df, state, year_range, YEARS) {
  if (!"TOTCHG_2022" %in% names(df)) {
    message("  charge trend: no charge data for ", state, " -- skipping")
    return(tibble(Note = paste("ED charge data not available for", state)) %>% make_flextable())
  }
  df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022), AYEAR %in% YEARS) %>%
    group_by(Year = AYEAR) %>%
    summarise(
      N            = n(),
      `Mean ($)`   = format(round(mean(TOTCHG_2022),           0), big.mark = ","),
      `Median ($)` = format(round(median(TOTCHG_2022),         0), big.mark = ","),
      `75th ($)`   = format(round(quantile(TOTCHG_2022, 0.75), 0), big.mark = ","),
      `Total ($)`  = format(round(sum(TOTCHG_2022, na.rm = TRUE), 0), big.mark = ","),
      .groups = "drop"
    ) %>%
    make_flextable(
      caption = "2020 reduction in total charges reflects decreased ED utilization during COVID-19."
    )
}


# -----------------------------------------------------------------------------
# make_t8()  -- severity + charges by mechanism  (unchanged)
# -----------------------------------------------------------------------------
make_t8 <- function(df, state, year_range, YEARS) {
  has_charges <- "TOTCHG_2022" %in% names(df)
  
  result <- df %>%
    filter(flag_target == 1, !is.na(mech_1), AYEAR %in% YEARS) %>%
    group_by(Mechanism = mech_1) %>%
    summarise(N = n(), `Mean ISS` = round(mean(riss, na.rm = TRUE), 1),
              `Med ISS` = round(median(riss, na.rm = TRUE), 1), .groups = "drop")
  
  if (has_charges) {
    result <- df %>%
      filter(flag_target == 1, !is.na(mech_1), !is.na(TOTCHG_2022), AYEAR %in% YEARS) %>%
      group_by(Mechanism = mech_1) %>%
      summarise(
        N = n(),
        `Mean ISS`   = round(mean(riss,   na.rm = TRUE), 1),
        `Med ISS`    = round(median(riss, na.rm = TRUE), 1),
        `Mean ($)`   = format(round(mean(TOTCHG_2022),   0), big.mark = ","),
        `Median ($)` = format(round(median(TOTCHG_2022), 0), big.mark = ","),
        .groups = "drop"
      )
  }
  
  result %>%
    arrange(desc(N)) %>%
    head(10) %>%
    make_flextable(
      caption = paste0(
        "Mechanism categories from CDC WISQARS/icdpicr2.",
        if (!has_charges) " Cost data not available for this state." else ""
      )
    )
}


# -----------------------------------------------------------------------------
# make_t9()  -- demographics by sector  (unchanged)
# -----------------------------------------------------------------------------
make_t9 <- function(df, state, year_range, YEARS) {
  df %>%
    filter(flag_target == 1, AYEAR %in% YEARS,
           sector_label %in% c("Agriculture", "Fishing")) %>%
    group_by(Sector = sector_label) %>%
    summarise(
      N            = n(),
      `Mean age`   = round(mean(AGE_HARMONIZED,   na.rm = TRUE), 1),
      `Median age` = round(median(AGE_HARMONIZED, na.rm = TRUE), 1),
      `% Under 18` = round(mean(AGE_HARMONIZED < 18, na.rm = TRUE) * 100, 1),
      `% 18-64`    = round(mean(AGE_HARMONIZED >= 18 & AGE_HARMONIZED <= 64, na.rm = TRUE) * 100, 1),
      `% 65+`      = round(mean(AGE_HARMONIZED >= 65, na.rm = TRUE) * 100, 1),
      .groups = "drop"
    ) %>%
    make_flextable()
}


# -----------------------------------------------------------------------------
# make_t10()  -- encounter type distribution  (unchanged)
# -----------------------------------------------------------------------------
make_t10 <- function(df, state, year_range, YEARS) {
  df %>%
    filter(flag_target == 1, AYEAR %in% YEARS) %>%
    count(`Encounter type` = encounter_type) %>%
    mutate(`%` = round(n / sum(n) * 100, 1)) %>%
    rename(N = n) %>%
    make_flextable(
      caption = paste0(
        "Encounter type from the 7th character of ICD-10-CM codes. ",
        "'Undetermined' includes records whose primary diagnosis (M/L/R/Z ",
        "chapter) carries no encounter designator."
      )
    )
}


# -----------------------------------------------------------------------------
# Table registry: selectable name -> (title, builder).
# Edit this list to add/remove/reorder tables; TABLES_TO_EXPORT and the
# `tables=` argument select from these names.
# -----------------------------------------------------------------------------
make_table_registry <- function() list(
  determination = list(title = "Case Determination (Confirmed/Suspected) by Sector", fn = make_determination_table),
  identification= list(title = "AFF Case Identification Summary",                     fn = make_t1),
  by_year       = list(title = "AFF Cases by Year",                                   fn = make_t2),
  iss_dist      = list(title = "Injury Severity Score Distribution",                  fn = make_t4),
  iss_sector    = list(title = "Injury Severity Score by Sector",                     fn = make_t5),
  cost_sector   = list(title = "ED Charges by Sector (2022 dollars)",                 fn = make_t6),
  cost_year     = list(title = "ED Charge Trends by Year (2022 dollars)",             fn = make_t7),
  mechanism     = list(title = "Injury Severity and Charges by Mechanism",           fn = make_t8),
  demographics  = list(title = "Demographic Characteristics by Sector",              fn = make_t9),
  encounter     = list(title = "Encounter Type Distribution",                         fn = make_t10)
)


# -----------------------------------------------------------------------------
# export_tables()
# Orchestrator. `tables` selects which tables (names from make_table_registry);
# NULL = all. A failing table is skipped with a warning rather than aborting.
# -----------------------------------------------------------------------------
export_tables <- function(df, output_path, state = "NY", YEARS = 2018:2022,
                          tables = NULL) {
  
  reg <- make_table_registry()
  if (is.null(tables)) tables <- names(reg)
  unknown <- setdiff(tables, names(reg))
  if (length(unknown))
    warning("export_tables(): unknown table name(s) skipped: ",
            paste(unknown, collapse = ", "))
  tables <- intersect(tables, names(reg))
  if (!length(tables)) { message("export_tables(): nothing selected -- no document written."); return(invisible(NULL)) }
  
  year_range <- paste0(min(YEARS), "-", max(YEARS))
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  message("Generating ", length(tables), " summary table(s) for state: ", state)
  
  doc <- read_docx() %>%
    body_add_par(paste("HCUP SEDD", state), style = "heading 1") %>%
    body_add_par("Agriculture, Forestry and Fishing Injury Analysis", style = "heading 2") %>%
    body_add_par("Summary Tables", style = "heading 2") %>%
    body_add_par(paste("Generated:", format(Sys.Date(), "%B %d, %Y")), style = "Normal") %>%
    body_add_par(paste0("Analysis years: ", year_range, " | State: ", state,
                        " | Data source: HCUP SEDD"), style = "Normal") %>%
    body_add_par("", style = "Normal")
  
  for (i in seq_along(tables)) {
    nm <- tables[i]; spec <- reg[[nm]]
    message(sprintf("  Table %d (%s): %s...", i, nm, spec$title))
    ft <- tryCatch(spec$fn(df, state, year_range, YEARS),
                   error = function(e) {
                     warning("Table '", nm, "' failed: ", conditionMessage(e)); NULL
                   })
    if (is.null(ft)) next
    doc <- doc %>%
      body_add_par(paste0("Table ", i, ". ", spec$title, ", ", state,
                          " SEDD ", year_range), style = "heading 2") %>%
      body_add_flextable(ft) %>%
      body_add_par("", style = "Normal") %>%
      body_add_break()
  }
  
  message("Writing Word document to: ", output_path)
  print(doc, target = output_path)
  message("Done.")
  invisible(doc)
}

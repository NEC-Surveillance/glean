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
# FlagMe.R
# AFF case attribution and classification (Rev: reframed 11.2026)
#
# PURPOSE:
#   Records reaching this script have ALREADY been identified as AFF cases by
#   the ICD-10-CM -> OIICS crosswalk (stage1_apply_crosswalk.R), which also
#   attaches each matched record's crosswalk attributes, including the
#   crosswalk's own case determination (`casedetermine`).
#
#   This script does NOT re-identify or independently score cases. It attaches
#   analytic variables that read directly from, or describe, the crosswalk's
#   output:
#     - the crosswalk's case determination (confirmed vs suspected) and sector;
#     - ICD-10-CM encounter type (initial / subsequent / sequela);
#     - descriptive injury classifications (body region, nature, source, event).
#
# WHY THERE IS NO OCCUPATIONAL SCORE HERE:
#   Earlier versions computed an "occupational evidence score" (occ_score, 0-3)
#   from the crosswalk's OIICS attribute columns (workeractivity, location,
#   event) plus external-cause codes, and derived a confirmed/probable label
#   from it. But those OIICS attributes are assigned BY the crosswalk and the
#   external-cause codes it keys on, so the score was a function of the
#   crosswalk's own output -- not an independent assessment of it. Agreement
#   between the score and the crosswalk's determination was therefore internal
#   consistency, not validation. The score has been removed; case status is read
#   directly from the crosswalk's determination (`casedetermine`).
#
#   Independent validation of the crosswalk is performed SEPARATELY, against
#   markers the crosswalk does not use -- the ICD-10-CM employment-status code
#   Y99.0 (injury during paid work), workers'-compensation payer, and patient
#   demographics -- in the convergent-validity analysis (see methods).
#
# FUNCTIONS:
#   flag_target_sectors()        -- attach crosswalk determination + sector
#   summarise_flags()            -- diagnostic summary of determination/sector
#   add_encounter_type()         -- derive initial/subsequent/sequela from ICD-10
#   add_injury_classifications() -- derive body region, nature, source, event
#
# LOOKUP TABLES (from OIICS_Lookups.R):
#   SOURCE1_LOOKUP   -- OIICS source1 code groupings
#   EVENT_LOOKUP     -- OIICS event code groupings
#   ST_NATURE_LOOKUP -- ICD-10-CM S/T prefix to injury nature mapping
#
# DEPENDENCIES:
#   dplyr, stringr
#   OIICS_Lookups.R (sourced at top of this file)
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
# =============================================================================

library(dplyr)
library(stringr)

# Load OIICS lookup tables
# ST_NATURE_LOOKUP, SOURCE1_LOOKUP, EVENT_LOOKUP defined here
source(file.path(CODE_DIR, "OIICS_Lookups.R"))


# -----------------------------------------------------------------------------
# flag_target_sectors()
#
# Attaches the crosswalk's case determination and sector as analytic variables.
# Every record passed in is already a crosswalk-identified AFF case; this
# function does not add or remove cases, it labels them.
#
# `casedetermine` is assigned by the crosswalk per matched code / combination
# (attached in stage1_apply_crosswalk.R). The NYCAMH/NEC crosswalk codes it as:
#     "1: true case, <Sector>"                 -> confirmed
#     "2: traumatic/acute, suspected <Sector>" -> suspected
# with the AFF sector named in the text.
#
# New variables added:
#   xwalk_confirmed     -- crosswalk determination "1: true case"      (0/1)
#   xwalk_suspected     -- crosswalk determination "2: ... suspected"  (0/1)
#   xwalk_determination -- factor: confirmed / suspected
#   xwalk_coded         -- any crosswalk determination present         (0/1)
#   xwalk_ag            -- crosswalk sector = agriculture              (0/1)
#   xwalk_fishing       -- crosswalk sector = fishing                  (0/1)
#   xwalk_forestry      -- crosswalk sector = forestry                 (0/1)
#   sector_label        -- single/combination sector label (factor)
#   flag_target         -- has a usable crosswalk determination        (0/1)
#   flag_pediatric      -- AGE_HARMONIZED < 18                         (0/1)
#
# Note on forestry: the crosswalk can identify occupational forestry only
# weakly in ED data (no distinct occupational forestry mechanism code; forest
# LOCATION has low specificity). Forestry counts should be read as exploratory;
# see methods. This is a property of the source coding, not of this script.
#
# Args:
#   df    : data frame after load_all_years() and harmonize_age(), carrying
#           `casedetermine` from the crosswalk
#   state : retained for call-signature compatibility; no longer used
#
# Returns:
#   df with determination, sector, and flag columns added
# -----------------------------------------------------------------------------
flag_target_sectors <- function(df, state = "NY") {
  
  if (!"casedetermine" %in% names(df)) {
    stop("flag_target_sectors(): `casedetermine` not found. Records must carry ",
         "the crosswalk's case determination (attached by ",
         "stage1_apply_crosswalk.R). Without it, case status cannot be assigned.")
  }
  
  df %>%
    mutate(
      # --- Crosswalk case determination (authoritative case status) ---
      xwalk_confirmed = as.integer(grepl("^\\s*1", casedetermine)),
      xwalk_suspected = as.integer(grepl("^\\s*2", casedetermine)),
      xwalk_coded     = as.integer(!is.na(casedetermine) & nzchar(trimws(casedetermine))),
      xwalk_determination = factor(
        case_when(
          xwalk_confirmed == 1 ~ "confirmed",
          xwalk_suspected == 1 ~ "suspected",
          TRUE                 ~ NA_character_
        ),
        levels = c("confirmed", "suspected")
      ),
      
      # --- Sector, read from the crosswalk's determination text ---
      xwalk_ag       = as.integer(grepl("Agricultur", casedetermine, ignore.case = TRUE)),
      xwalk_fishing  = as.integer(grepl("Fishing",    casedetermine, ignore.case = TRUE)),
      xwalk_forestry = as.integer(grepl("Forestr",    casedetermine, ignore.case = TRUE)),
      
      sector_label = factor(
        case_when(
          xwalk_ag == 1 & xwalk_forestry == 0 & xwalk_fishing == 0 ~ "Agriculture",
          xwalk_forestry == 1 & xwalk_ag == 0 & xwalk_fishing == 0 ~ "Forestry",
          xwalk_fishing == 1 & xwalk_ag == 0 & xwalk_forestry == 0 ~ "Fishing",
          xwalk_ag == 1 & xwalk_forestry == 1 & xwalk_fishing == 0 ~ "Agriculture/Forestry",
          xwalk_ag == 1 & xwalk_fishing == 1 & xwalk_forestry == 0 ~ "Agriculture/Fishing",
          xwalk_forestry == 1 & xwalk_fishing == 1 & xwalk_ag == 0 ~ "Forestry/Fishing",
          xwalk_ag == 1 & xwalk_forestry == 1 & xwalk_fishing == 1 ~ "All sectors",
          TRUE                                                     ~ "Unspecified"
        ),
        levels = c("Agriculture", "Forestry", "Fishing",
                   "Agriculture/Forestry", "Agriculture/Fishing",
                   "Forestry/Fishing", "All sectors", "Unspecified")
      ),
      
      # --- Case membership and pediatric flag ---
      # Every record here is a crosswalk-identified AFF case; flag_target marks
      # those carrying a usable determination (confirmed or suspected).
      flag_target    = as.integer(xwalk_confirmed == 1 | xwalk_suspected == 1),
      flag_pediatric = as.integer(AGE_HARMONIZED < 18)
    )
}


# -----------------------------------------------------------------------------
# summarise_flags()
#
# Prints a diagnostic summary of determination and sector for quality control.
# Call after flag_target_sectors() to verify expected case counts.
#
# Args:
#   df    : data frame after flag_target_sectors()
#   state : state abbreviation for display
#
# Returns:
#   invisible(NULL) -- prints summary to console
# -----------------------------------------------------------------------------
summarise_flags <- function(df, state = "") {
  
  cat("\n=== FLAG SUMMARY", if (nchar(state) > 0) paste0("(", state, ")") else "", "===\n")
  cat("Total records:          ", nrow(df), "\n")
  cat("flag_target == 1:       ", sum(df$flag_target == 1, na.rm = TRUE), "\n")
  
  cat("\nCrosswalk determination (casedetermine):\n")
  print(table(df$xwalk_determination, useNA = "always"))
  
  cat("\nSector:\n")
  print(table(df$sector_label, useNA = "always"))
  
  cat("=========================================\n\n")
  invisible(NULL)
}


# -----------------------------------------------------------------------------
# add_encounter_type()
#
# Derives ICD-10-CM encounter type from the 7th character of diagnosis codes.
# Applied sequentially to dx1, dx2, dx3, then I10_DX1 as fallback.
#
# ICD-10-CM 7th character encounter designators:
#   A = Initial encounter (acute injury, first time seeking care)
#   D = Subsequent encounter (routine healing, follow-up)
#   S = Sequela (late effect of prior injury)
#
# Note: Many ICD-10-CM codes (M, L, R, Z chapters) do not carry
# encounter designators. These are classified as "Undetermined".
#
# New variable added:
#   encounter_type : Initial / Subsequent / Sequela / Undetermined
#
# Args:
#   df : data frame with dx1, dx2, dx3, I10_DX1 columns
#
# Returns:
#   df with encounter_type column added
# -----------------------------------------------------------------------------
add_encounter_type <- function(df) {
  
  message("  Detecting encounter type from: dx1, dx2, dx3, then I10_DX1")
  
  # Extract 7th character from a code string
  get_7th <- function(x) {
    ifelse(is.na(x) | nchar(trimws(x)) < 7, NA_character_,
           substr(trimws(x), 7, 7))
  }
  
  # Map 7th character to encounter type
  map_encounter <- function(ch) {
    case_when(
      ch == "A" ~ "Initial",
      ch == "D" ~ "Subsequent",
      ch == "S" ~ "Sequela",
      TRUE      ~ NA_character_
    )
  }
  
  df %>%
    mutate(
      .e1 = map_encounter(get_7th(dx1)),
      .e2 = map_encounter(get_7th(dx2)),
      .e3 = map_encounter(get_7th(dx3)),
      .e4 = map_encounter(get_7th(I10_DX1)),
      
      # Use first non-NA encounter type found
      encounter_type = case_when(
        !is.na(.e1) ~ .e1,
        !is.na(.e2) ~ .e2,
        !is.na(.e3) ~ .e3,
        !is.na(.e4) ~ .e4,
        TRUE        ~ "Undetermined"
      )
    ) %>%
    select(-.e1, -.e2, -.e3, -.e4)
}


# -----------------------------------------------------------------------------
# add_injury_classifications()
#
# Derives five injury classification variables using two approaches:
#
# APPROACH 1 -- Regex pattern matching on I10_DX1 (no lookup table):
#   injury_bodyregion : body region from first 3 characters of I10_DX1
#                       S00-S09=head, S10-S19=neck, S20-S29=thorax, etc.
#                       Simple prefix matching -- no join needed.
#
# APPROACH 2 -- Lookup table joins (from OIICS_Lookups.R):
#   injury_nature         : specific injury type from ST_NATURE_LOOKUP
#                           joined on 3-character S/T prefix
#   injury_nature_grouped : grouped version (fracture, open wound, etc.)
#   source1_grouped       : grouped primary source from SOURCE1_LOOKUP
#                           joined on numeric code extracted from source1
#                           e.g. "5154 - Horses, equines" -> code "5154"
#   event_grouped         : grouped event from EVENT_LOOKUP
#                           joined on numeric code extracted from event
#                           e.g. "6220 - Struck by animal" -> code "6220"
#
# These are descriptive classifications of the crosswalk-assigned OIICS
# source/event and the clinical diagnosis; they are not case-determination
# logic. Original source1 and event variables are retained alongside the
# grouped versions.
#
# Dependencies:
#   SOURCE1_LOOKUP, EVENT_LOOKUP, ST_NATURE_LOOKUP from OIICS_Lookups.R
#   I10_DX1, source1, event columns in df
#
# Args:
#   df : analytic dataset
#
# Returns:
#   df with five new classification columns added
# -----------------------------------------------------------------------------
add_injury_classifications <- function(df) {
  
  # --- Step 1: Body region from I10_DX1 S/T prefix (regex matching) ---
  if ("I10_DX1" %in% names(df)) {
    
    df <- df %>%
      mutate(
        st_prefix = substr(I10_DX1, 1, 3),
        
        # Body region from S/T code prefix
        # S00-S09: Head    S10-S19: Neck      S20-S29: Thorax
        # S30-S39: Abdomen/pelvis             S40-S49: Shoulder/upper arm
        # S50-S59: Elbow/forearm              S60-S69: Wrist/hand/fingers
        # S70-S79: Hip/thigh                  S80-S89: Knee/lower leg
        # S90-S99: Ankle/foot
        # T codes: burns, poisoning, environmental, complications
        injury_bodyregion = case_when(
          is.na(I10_DX1)                        ~ NA_character_,
          grepl("^S0[0-9]", I10_DX1)            ~ "head",
          grepl("^S1[0-9]", I10_DX1)            ~ "neck",
          grepl("^S2[0-9]", I10_DX1)            ~ "thorax",
          grepl("^S3[0-9]", I10_DX1)            ~ "abdomen_pelvis",
          grepl("^S4[0-9]", I10_DX1)            ~ "shoulder_upper_arm",
          grepl("^S5[0-9]", I10_DX1)            ~ "elbow_forearm",
          grepl("^S6[0-9]", I10_DX1)            ~ "wrist_hand_fingers",
          grepl("^S7[0-9]", I10_DX1)            ~ "hip_thigh",
          grepl("^S8[0-9]", I10_DX1)            ~ "knee_lower_leg",
          grepl("^S9[0-9]", I10_DX1)            ~ "ankle_foot",
          grepl("^T0[0-7]", I10_DX1)            ~ "multiple_regions",
          grepl("^T1[4]",   I10_DX1)            ~ "unspecified_region",
          grepl("^T2[0-5]", I10_DX1)            ~ "burns_external",
          grepl("^T3[0-2]", I10_DX1)            ~ "burns_multiple",
          grepl("^T3[3-4]", I10_DX1)            ~ "frostbite",
          grepl("^T6[0-5]", I10_DX1)            ~ "toxic_chemical_exposure",
          grepl("^T6[6-9]|^T7[0-8]", I10_DX1)  ~ "environmental_effects",
          grepl("^T7[9]|^T8", I10_DX1)          ~ "complications_late_effects",
          grepl("^[ST]",    I10_DX1)            ~ "other_st_code",
          TRUE                                   ~ "not_st_code"
        )
      ) %>%
      # Join injury nature from ST_NATURE_LOOKUP (3-character prefix join)
      left_join(
        ST_NATURE_LOOKUP %>%
          select(prefix, injury_nature, injury_nature_grouped),
        by = c("st_prefix" = "prefix")
      ) %>%
      mutate(
        # Fill T codes and non-S/T codes not covered by lookup
        injury_nature = case_when(
          !is.na(injury_nature)                  ~ injury_nature,
          is.na(I10_DX1)                         ~ NA_character_,
          grepl("^T3[6-9]|^T[45]", I10_DX1)     ~ "poisoning_adverse_effect",
          grepl("^T6[0-5]",        I10_DX1)      ~ "toxic_exposure",
          grepl("^T6[6-9]|^T7[0-8]", I10_DX1)   ~ "environmental_effect",
          grepl("^T7[9]|^T8",      I10_DX1)      ~ "complication_late_effect",
          grepl("^[ST]",           I10_DX1)      ~ "other_st_code",
          TRUE                                    ~ "not_st_code"
        ),
        injury_nature_grouped = case_when(
          !is.na(injury_nature_grouped)           ~ injury_nature_grouped,
          injury_nature == "poisoning_adverse_effect" ~ "poisoning_toxic",
          injury_nature == "toxic_exposure"           ~ "poisoning_toxic",
          injury_nature == "environmental_effect"     ~ "burn_environmental",
          injury_nature == "complication_late_effect" ~ "other_injury",
          injury_nature %in% c("other_st_code",
                               "not_st_code")        ~ "other_injury",
          TRUE                                        ~ NA_character_
        )
      ) %>%
      select(-st_prefix)
    
  } else {
    message("  add_injury_classifications: I10_DX1 not found -- ",
            "body region and nature variables set to NA")
    df <- df %>%
      mutate(
        injury_bodyregion     = NA_character_,
        injury_nature         = NA_character_,
        injury_nature_grouped = NA_character_
      )
  }
  
  # --- Step 2: source1 grouped from SOURCE1_LOOKUP ---
  if ("source1" %in% names(df)) {
    df <- df %>%
      mutate(
        # Extract leading numeric code from OIICS string
        # e.g. "5154 - Horses, equines" -> "5154"
        source1_code = trimws(sub(" -.*", "", source1))
      ) %>%
      left_join(SOURCE1_LOOKUP, by = "source1_code") %>%
      mutate(
        source1_grouped = case_when(
          !is.na(source1_grouped) ~ source1_grouped,
          is.na(source1)          ~ NA_character_,
          TRUE                    ~ "other_unspecified"
        )
      ) %>%
      select(-source1_code)
  } else {
    message("  add_injury_classifications: source1 not found -- ",
            "source1_grouped set to NA")
    df <- df %>% mutate(source1_grouped = NA_character_)
  }
  
  # --- Step 3: event grouped from EVENT_LOOKUP ---
  if ("event" %in% names(df)) {
    df <- df %>%
      mutate(
        # Extract leading numeric code from OIICS string
        # e.g. "6220 - Struck by animal- unspecified" -> "6220"
        event_code = trimws(sub(" -.*", "", event))
      ) %>%
      left_join(EVENT_LOOKUP, by = "event_code") %>%
      mutate(
        event_grouped = case_when(
          !is.na(event_grouped) ~ event_grouped,
          is.na(event)          ~ NA_character_,
          TRUE                  ~ "other_unspecified"
        )
      ) %>%
      select(-event_code)
  } else {
    message("  add_injury_classifications: event not found -- ",
            "event_grouped set to NA")
    df <- df %>% mutate(event_grouped = NA_character_)
  }
  
  message("  Injury classifications added: injury_bodyregion, ",
          "injury_nature, injury_nature_grouped, ",
          "source1_grouped, event_grouped")
  
  return(df)
}

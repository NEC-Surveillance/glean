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
# OIICS_Lookups.R
# Lookup tables for OIICS code classification
#
# Tables:
#   SOURCE1_LOOKUP        -- maps source1 OIICS codes to grouped categories
#   EVENT_LOOKUP          -- maps event OIICS codes to grouped categories
#   ST_NATURE_LOOKUP      -- maps ICD-10-CM S/T prefixes to injury nature
#
# These are sourced by FlagMe.R at file load time.
# Keeping lookups in a separate file makes FlagMe.R easier to read
# and allows lookups to be updated without touching pipeline logic.
#
# All category labels use underscores and lowercase for classifier compatibility.
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
# =============================================================================

library(dplyr)
library(tidyr)

# -----------------------------------------------------------------------------
# SOURCE1_LOOKUP
# Maps OIICS source1 codes to grouped categories
# Based on NY SEDD 2018-2022 observed values (28 unique codes)
#
# Groups:
#   large_animals       -- horses, cattle, swine, unspecified mammals
#   poultry             -- chickens, turkeys, ducks, geese
#   fish_aquatic        -- fish, water/marine structures
#   agricultural_machinery -- harvesting, grain, PTOs, general ag machinery
#   general_machinery   -- off-road vehicles, industrial equipment
#   vehicles            -- commercial fishing vessels, animal-powered vehicles
#   water_marine        -- piers, wharfs, bodies of water
#   unspecified         -- unspecified animals, machinery, sources
# -----------------------------------------------------------------------------
SOURCE1_LOOKUP <- tribble(
  ~source1_code, ~source1_grouped,
  
  # Large animals
  "5154", "large_animals",   # Horses, equines
  "5153", "large_animals",   # Cattle, bovines
  "5157", "large_animals",   # Swine, porcines
  "5150", "large_animals",   # Mammals- unspecified
  "5159", "large_animals",   # Mammals- n.e.c.
  
  # Poultry
  "5112", "poultry",         # Chickens, turkeys
  "5113", "poultry",         # Ducks, geese
  
  # Fish and aquatic
  "5121", "fish_aquatic",    # Fish
  "6382", "water_marine",    # Piers, wharfs, water docks
  "670",  "water_marine",    # Bodies of water- unspecified
  
  # Agricultural machinery
  "319",  "agricultural_machinery",  # Other agricultural and garden machinery
  "310",  "agricultural_machinery",  # Agricultural and garden machinery- unspecified
  "3110", "agricultural_machinery",  # Harvesting and threshing machinery- unspecified
  "3119", "agricultural_machinery",  # Harvesting and threshing machinery- n.e.c.
  "3159", "agricultural_machinery",  # Grain, forage, feed processing machinery
  "4743", "agricultural_machinery",  # Powered take offs (PTOs)
  "30",   "agricultural_machinery",  # Machinery- unspecified
  
  # General/industrial machinery and vehicles
  "869",  "general_machinery",  # Off-road or industrial vehicle-powered n.e.c.
  "860",  "general_machinery",  # Off-road or industrial vehicle- unspecified
  "8620", "general_machinery",  # Industrial vehicle- material hauling
  "3427", "general_machinery",  # Derricks and related equipment
  "3430", "general_machinery",  # Elevators, hoists, lifts
  
  # Vehicles
  "832",  "vehicles",        # Commercial fishing vessel
  "850",  "vehicles",        # Animal or human-powered vehicle- unspecified
  "851",  "vehicles",        # Bicycle, pedal cycle
  "853",  "vehicles",        # Animal-powered wagon
  
  # Unspecified
  "510",  "animals_unspecified",  # Animals- unspecified
  "50",   "animals_unspecified"   # Animals, plants, persons- unspecified
)

# Extract numeric code from full source1 string for joining
# source1 values look like "5154 - Horses, equines"
# We extract the leading numeric code


# -----------------------------------------------------------------------------
# EVENT_LOOKUP
# Maps OIICS event codes to grouped categories
# Based on NY SEDD 2018-2022 observed values (34 unique codes)
#
# Groups:
#   animal_contact      -- struck by, bitten by, contact with animals
#   animal_transport    -- incidents involving animal transportation
#   land_vehicle        -- roadway and nonroadway motorized land vehicle incidents
#   water_vehicle       -- incidents onboard or involving water vehicles
#   fall                -- falls, slips, trips
#   equipment_contact   -- contact with running/non-running equipment
#   general_contact     -- unspecified contact incidents
#   fire_other          -- fire, other/unspecified events
# -----------------------------------------------------------------------------
EVENT_LOOKUP <- tribble(
  ~event_code, ~event_grouped,
  
  # Animal contact
  "6220", "animal_contact",    # Struck by animal- unspecified
  "620",  "animal_contact",    # Contact with animals- unspecified
  "6213", "animal_contact",    # Non-venomous animal bites
  "6229", "animal_contact",    # Struck by animal- n.e.c.
  "628",  "animal_contact",    # Multiple types of contact with animals
  "629",  "animal_contact",    # Contact with animals- n.e.c.
  
  # Animal transportation
  "2419", "animal_transport",  # Animal transportation incident- n.e.c.
  "2413", "animal_transport",  # Thrown, fell, or jumped from animal transport
  "2412", "animal_transport",  # Animal transportation collision nonroadway
  
  # Land vehicle incidents
  "270",  "land_vehicle",      # Nonroadway incident motorized land vehicle
  "269",  "land_vehicle",      # Roadway incident motorized land vehicle n.e.c.
  "260",  "land_vehicle",      # Roadway incidents motorized land vehicle
  "2730", "land_vehicle",      # Nonroadway noncollision incident
  
  # Water vehicle incidents
  "2244", "water_vehicle",     # Fall, contact incident onboard water vehicle
  "2240", "water_vehicle",     # Incidents onboard water vehicle normal operation
  "220",  "water_vehicle",     # Water vehicle incidents- unspecified
  "2242", "water_vehicle",     # Fall, jump from water vehicle
  "2220", "water_vehicle",     # Water vehicle collision- unspecified
  "2229", "water_vehicle",     # Collision between water vehicle and objects
  "229",  "water_vehicle",     # Other water vehicle incident n.e.c.
  "2221", "water_vehicle",     # Collision between water vehicles
  "223",  "water_vehicle",     # Capsized or sinking water vehicle
  "2241", "water_vehicle",     # Fires, explosions onboard water vehicle
  
  # Falls
  "410",  "fall",              # Fall to lower level- unspecified
  "731",  "fall",              # Climbing or stepping- up or down
  "40",   "fall",              # Fall, slip, trip- unspecified
  
  # Equipment contact
  "650",  "equipment_contact", # Struck by running powered equipment
  "660",  "equipment_contact", # Contact with non-running objects or equipment
  "653",  "equipment_contact", # Caught, entangled in running powered equipment
  "6430", "equipment_contact", # Struck by falling object
  
  # General contact
  "60",   "general_contact",   # Contact incidents- unspecified
  "69",   "general_contact",   # Contact- n.e.c.
  
  # Fire and other
  "320",  "fire_other",        # Fire- unspecified
  "990",  "fire_other"         # Event or exposure- unspecified
)


# -----------------------------------------------------------------------------
# ST_NATURE_LOOKUP
# Maps 3-character ICD-10-CM S/T code prefixes to injury nature
# Used by add_injury_classifications() in FlagMe.R
#
# All labels use underscores and lowercase for classifier compatibility.
# injury_nature_grouped collapses to ~12 broad categories.
# -----------------------------------------------------------------------------
ST_NATURE_LOOKUP <- tribble(
  ~prefix, ~injury_nature,                              ~injury_nature_grouped,
  # Head
  "S00", "superficial_injury_head",                    "superficial_open_wound",
  "S01", "open_wound_head",                            "superficial_open_wound",
  "S02", "fracture_skull_facial",                      "fracture",
  "S03", "dislocation_sprain_jaw",                     "dislocation_sprain_strain",
  "S04", "nerve_injury_cranial",                       "nerve_injury",
  "S05", "eye_orbit_injury",                           "other_injury",
  "S06", "intracranial_injury",                        "other_injury",
  "S07", "crushing_head",                              "crushing_injury",
  "S08", "traumatic_amputation_scalp_ear",             "traumatic_amputation",
  "S09", "other_head_injury",                          "other_injury",
  # Neck
  "S10", "superficial_injury_neck",                    "superficial_open_wound",
  "S11", "open_wound_neck",                            "superficial_open_wound",
  "S12", "fracture_cervical_spine",                    "fracture",
  "S13", "dislocation_sprain_neck",                    "dislocation_sprain_strain",
  "S14", "nerve_injury_neck",                          "nerve_injury",
  "S15", "blood_vessel_injury_neck",                   "blood_vessel_injury",
  "S16", "muscle_tendon_neck",                         "muscle_tendon_injury",
  "S17", "crushing_neck",                              "crushing_injury",
  "S19", "other_neck_injury",                          "other_injury",
  # Thorax
  "S20", "superficial_injury_thorax",                  "superficial_open_wound",
  "S21", "open_wound_thorax",                          "superficial_open_wound",
  "S22", "fracture_rib_sternum",                       "fracture",
  "S23", "dislocation_sprain_thorax",                  "dislocation_sprain_strain",
  "S24", "nerve_injury_thorax",                        "nerve_injury",
  "S25", "blood_vessel_injury_thorax",                 "blood_vessel_injury",
  "S26", "heart_injury",                               "other_injury",
  "S27", "lung_intrathoracic_injury",                  "other_injury",
  "S28", "crushing_thorax",                            "crushing_injury",
  "S29", "other_thorax_injury",                        "other_injury",
  # Abdomen/pelvis
  "S30", "superficial_injury_abdomen_pelvis",          "superficial_open_wound",
  "S31", "open_wound_abdomen_pelvis",                  "superficial_open_wound",
  "S32", "fracture_lumbar_pelvis",                     "fracture",
  "S33", "dislocation_sprain_lumbar",                  "dislocation_sprain_strain",
  "S34", "nerve_injury_lumbar_pelvis",                 "nerve_injury",
  "S35", "blood_vessel_injury_abdomen",                "blood_vessel_injury",
  "S36", "abdominal_organ_injury",                     "other_injury",
  "S37", "pelvic_organ_injury",                        "other_injury",
  "S38", "crushing_abdomen_pelvis",                    "crushing_injury",
  "S39", "other_abdomen_pelvis_injury",                "other_injury",
  # Shoulder/upper arm
  "S40", "superficial_injury_shoulder",                "superficial_open_wound",
  "S41", "open_wound_shoulder",                        "superficial_open_wound",
  "S42", "fracture_shoulder_upper_arm",                "fracture",
  "S43", "dislocation_sprain_shoulder",                "dislocation_sprain_strain",
  "S44", "nerve_injury_shoulder",                      "nerve_injury",
  "S45", "blood_vessel_injury_shoulder",               "blood_vessel_injury",
  "S46", "muscle_tendon_shoulder",                     "muscle_tendon_injury",
  "S47", "crushing_shoulder",                          "crushing_injury",
  "S48", "traumatic_amputation_shoulder_arm",          "traumatic_amputation",
  "S49", "other_shoulder_upper_arm_injury",            "other_injury",
  # Elbow/forearm
  "S50", "superficial_injury_elbow_forearm",           "superficial_open_wound",
  "S51", "open_wound_elbow_forearm",                   "superficial_open_wound",
  "S52", "fracture_forearm",                           "fracture",
  "S53", "dislocation_sprain_elbow",                   "dislocation_sprain_strain",
  "S54", "nerve_injury_elbow_forearm",                 "nerve_injury",
  "S55", "blood_vessel_injury_forearm",                "blood_vessel_injury",
  "S56", "muscle_tendon_forearm",                      "muscle_tendon_injury",
  "S57", "crushing_elbow_forearm",                     "crushing_injury",
  "S58", "traumatic_amputation_forearm",               "traumatic_amputation",
  "S59", "other_elbow_forearm_injury",                 "other_injury",
  # Wrist/hand/fingers
  "S60", "superficial_injury_wrist_hand",              "superficial_open_wound",
  "S61", "open_wound_wrist_hand_finger",               "superficial_open_wound",
  "S62", "fracture_wrist_hand",                        "fracture",
  "S63", "dislocation_sprain_wrist_hand",              "dislocation_sprain_strain",
  "S64", "nerve_injury_wrist_hand",                    "nerve_injury",
  "S65", "blood_vessel_injury_wrist_hand",             "blood_vessel_injury",
  "S66", "muscle_tendon_wrist_hand",                   "muscle_tendon_injury",
  "S67", "crushing_wrist_hand",                        "crushing_injury",
  "S68", "traumatic_amputation_wrist_hand_finger",     "traumatic_amputation",
  "S69", "other_wrist_hand_injury",                    "other_injury",
  # Hip/thigh
  "S70", "superficial_injury_hip_thigh",               "superficial_open_wound",
  "S71", "open_wound_hip_thigh",                       "superficial_open_wound",
  "S72", "fracture_hip_femur",                         "fracture",
  "S73", "dislocation_sprain_hip",                     "dislocation_sprain_strain",
  "S74", "nerve_injury_hip_thigh",                     "nerve_injury",
  "S75", "blood_vessel_injury_hip_thigh",              "blood_vessel_injury",
  "S76", "muscle_tendon_hip_thigh",                    "muscle_tendon_injury",
  "S77", "crushing_hip_thigh",                         "crushing_injury",
  "S78", "traumatic_amputation_hip_thigh",             "traumatic_amputation",
  "S79", "other_hip_thigh_injury",                     "other_injury",
  # Knee/lower leg
  "S80", "superficial_injury_knee_lower_leg",          "superficial_open_wound",
  "S81", "open_wound_knee_lower_leg",                  "superficial_open_wound",
  "S82", "fracture_lower_leg_ankle",                   "fracture",
  "S83", "dislocation_sprain_knee",                    "dislocation_sprain_strain",
  "S84", "nerve_injury_lower_leg",                     "nerve_injury",
  "S85", "blood_vessel_injury_lower_leg",              "blood_vessel_injury",
  "S86", "muscle_tendon_lower_leg",                    "muscle_tendon_injury",
  "S87", "crushing_lower_leg",                         "crushing_injury",
  "S88", "traumatic_amputation_lower_leg",             "traumatic_amputation",
  "S89", "other_lower_leg_injury",                     "other_injury",
  # Ankle/foot
  "S90", "superficial_injury_ankle_foot",              "superficial_open_wound",
  "S91", "open_wound_ankle_foot",                      "superficial_open_wound",
  "S92", "fracture_foot",                              "fracture",
  "S93", "dislocation_sprain_ankle_foot",              "dislocation_sprain_strain",
  "S94", "nerve_injury_ankle_foot",                    "nerve_injury",
  "S95", "blood_vessel_injury_ankle_foot",             "blood_vessel_injury",
  "S96", "muscle_tendon_ankle_foot",                   "muscle_tendon_injury",
  "S97", "crushing_ankle_foot",                        "crushing_injury",
  "S98", "traumatic_amputation_ankle_foot_toe",        "traumatic_amputation",
  "S99", "other_ankle_foot_injury",                    "other_injury",
  # T codes
  "T07", "multiple_injuries",                          "multiple_unspecified",
  "T14", "unspecified_injury",                         "multiple_unspecified",
  "T20", "burn_head_neck",                             "burn_environmental",
  "T21", "burn_trunk",                                 "burn_environmental",
  "T22", "burn_shoulder_upper_limb",                   "burn_environmental",
  "T23", "burn_wrist_hand",                            "burn_environmental",
  "T24", "burn_lower_limb",                            "burn_environmental",
  "T25", "burn_ankle_foot",                            "burn_environmental",
  "T30", "burn_unspecified",                           "burn_environmental",
  "T31", "burn_by_extent",                             "burn_environmental",
  "T32", "corrosion_by_extent",                        "burn_environmental",
  "T33", "frostbite",                                  "burn_environmental",
  "T34", "frostbite_with_tissue_necrosis",             "burn_environmental"
)

message("OIICS_Lookups.R loaded: SOURCE1_LOOKUP, EVENT_LOOKUP, ST_NATURE_LOOKUP")
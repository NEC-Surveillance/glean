# Data dictionary — SEDD analytic dataset

Variables in the **curated** SEDD export (`EXPORT_VARS <- "curated"`), produced by `R/run_SEDD.R`. Files: `HCUP_<ST>_sedd_Data.csv` (per state) and `HCUP_AllStates_sedd_Data.csv` (combined). Selection is tolerant (`any_of`), so a variable absent for a given state is simply omitted from that state's file.

Case identification and sector come from the ICD-10-CM → OIICS crosswalk. **There is no occupational evidence score.** Earlier releases carried a derived score (`occ_score`) and a score-based confidence label (`aff_confidence`, `flag_human_*`); these have been **retired** and replaced by the `xwalk_*` family below, which reads case status directly from the crosswalk's own determination. See `R/FlagMe.R` for the rationale.

The full `I10_DX1 … I10_DXn` array is also exported (added by pattern), beyond the variables listed here, to keep the diagnosis codes available for audit.

## Identifiers

| Variable | Type | Description |
|---|---|---|
| `KEY` | chr | HCUP record identifier (kept as text to preserve exact joins). |
| `STATE` | factor | State abbreviation. |
| `AYEAR` | int | Admission/discharge year. |
| `AMONTH` | int | Admission month (1–12); may be masked in some states. |
| `ZIP` | chr | Patient ZIP code (as released by the state). |

## Demographics

| Variable | Type | Description |
|---|---|---|
| `AGE_HARMONIZED` | num | Age in years, harmonized across states (continuous states direct; grouped states (ME) set to HCUP age-band midpoints). |
| `age_group` | factor | General age grouping (= `age_group_ag`). |
| `age_group_ag` | factor | Agriculture age bands: ≤20, 21–40, 41–60, 61–80, 81+. |
| `age_group_fishing` | factor | Fishing age bands: ≤30, 31–60, 61+. |
| `age_group_forestry` | factor | Forestry age bands: ≤30, 31–60, 61+. |
| `FEMALE` | int | Sex: 1 = female, 0 = male. |
| `RACE` | int | HCUP race/ethnicity code. |
| `HISPANIC` | int | HCUP Hispanic indicator. |
| `ZIPINC_QRTL` | int | Median household income quartile for patient ZIP (1–4). |
| `DISPUNIFORM` | int | Uniform discharge disposition. |

## Payer and record linkage

| Variable | Type | Description |
|---|---|---|
| `PAY1` | int | Primary expected payer (HCUP code). |
| `PAY1_X` | chr | Primary payer, state-specific detail. |
| `VisitLink` | chr | Verified person linkage ID (where available). |
| `DaysToEvent` | chr | Timing offset used with `VisitLink` for longitudinal linkage. |

## Sector and crosswalk determination

The authoritative case-status variables, read from the crosswalk's `casedetermine` field.

| Variable | Type | Description |
|---|---|---|
| `casedetermine` | chr | Raw crosswalk determination text, e.g. `"1: true case, Agriculture"` or `"2: traumatic/acute, suspected Fishing"`. |
| `xwalk_confirmed` | 0/1 | Crosswalk determination begins `"1"` (confirmed / true case). |
| `xwalk_suspected` | 0/1 | Crosswalk determination begins `"2"` (suspected). |
| `xwalk_determination` | factor | `confirmed` / `suspected`. |
| `xwalk_coded` | 0/1 | Any crosswalk determination present. |
| `xwalk_ag` | 0/1 | Crosswalk sector includes Agriculture. |
| `xwalk_fishing` | 0/1 | Crosswalk sector includes Fishing. |
| `xwalk_forestry` | 0/1 | Crosswalk sector includes Forestry. |
| `sector_label` | factor | Single/combination sector: Agriculture, Forestry, Fishing, Agriculture/Forestry, Agriculture/Fishing, Forestry/Fishing, All sectors, Unspecified. |
| `flag_target` | 0/1 | Record carries a usable determination (confirmed or suspected). |
| `flag_pediatric` | 0/1 | `AGE_HARMONIZED < 18`. |

> **Forestry caveat:** forestry is identified only weakly in ED data (no distinct occupational-forestry mechanism code; forest *location* has low specificity). Treat forestry counts as exploratory.

## Matched crosswalk diagnosis codes

| Variable | Type | Description |
|---|---|---|
| `dx1`, `dx2`, `dx3` | chr | The ICD-10-CM code(s) that triggered the crosswalk match (single-code match populates `dx1`; combination matches populate up to three). |

## Mechanism and intent

| Variable | Type | Description |
|---|---|---|
| `mech_1` | chr | Primary injury mechanism (CDC WISQARS / `icdpicr2`). |
| `intent_1` | chr | Primary injury intent (unintentional, assault, etc.). |

## Injury severity (`icdpicr2`)

| Variable | Type | Description |
|---|---|---|
| `riss` | num | Injury Severity Score (ISS). |
| `niss` | num | New Injury Severity Score. |
| `maxais` | num | Maximum Abbreviated Injury Scale score. |
| `mxaisbr_H`,`_F`,`_C`,`_A`,`_E`,`_G` | num | Max AIS by body region (head, face, chest, abdomen, extremity, general/external). |
| `PmortTQP` | num | Predicted mortality, Trauma Quality Program model. |
| `PmortNIS` | num | Predicted mortality, NIS model. |

## Charges (2022 dollars) and components

Charges are **billed hospital charges, not costs**, inflation-adjusted to 2022 dollars using the BLS medical-care-services CPI (CUUR0000SAM2). Itemized components are populated only for states with revenue-code line items (NY/NJ/MD); total-only states (MA/VT/RI) carry `TOTCHG_2022` with component columns `NA`; ME has no dollar charges.

| Variable | Type | Description |
|---|---|---|
| `TOTCHG_2022` | num | Total charge, 2022 dollars. |
| `chg_ed_facility` | num | ED facility charge component. |
| `chg_lab` | num | Laboratory component. |
| `chg_imaging` | num | Imaging component. |
| `chg_pharmacy` | num | Pharmacy / supplies component. |
| `chg_observation` | num | Observation component. |
| `chg_other` | num | Other charges. |
| `pct_chg_ed` | num | ED facility share of total charge. |
| `pct_chg_imaging` | num | Imaging share of total charge. |
| `TOTCHG_estimated` | num | Estimated total charge (internal model), where applicable. |

## Estimated costs

| Variable | Type | Description |
|---|---|---|
| `cost_peterson_attributable` | num | Mechanism-specific 12-month attributable medical cost (Peterson et al. 2021), 2022 dollars. **Not** an ED-visit charge; see `R/Estimate_Costs_Peterson.R`. |
| `cost_source` | chr | Which cost measure applies: actual billed charges vs. Peterson attributable vs. unavailable. |
| `cost_for_analysis` | num | Unified cost field (actual charge where present, else Peterson). Mixes two different measures — use with the caveat documented in code. |

## Encounter type

| Variable | Type | Description |
|---|---|---|
| `encounter_type` | chr | ICD-10-CM 7th-character encounter: Initial / Subsequent / Sequela / Undetermined. |

## OIICS crosswalk attributes (descriptive)

Assigned by the crosswalk to the matched code/combination.

| Variable | Type | Description |
|---|---|---|
| `workeractivity` | chr | OIICS worker activity. |
| `location` | chr | OIICS location. |
| `event` | chr | OIICS event/exposure. |
| `source1` | chr | OIICS primary source. |
| `source2` | chr | OIICS secondary source. |
| `source1_grouped` | chr | Grouped primary source (from `OIICS_Lookups.R`). |
| `event_grouped` | chr | Grouped event (from `OIICS_Lookups.R`). |

## Injury classification

| Variable | Type | Description |
|---|---|---|
| `injury_bodyregion` | chr | Body region from the `I10_DX1` S/T prefix (head, neck, thorax, …). |
| `injury_nature` | chr | Injury nature from the S/T prefix lookup. |
| `injury_nature_grouped` | chr | Grouped injury nature (fracture, open wound, burn/environmental, …). |

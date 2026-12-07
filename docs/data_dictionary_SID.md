# Data dictionary — SID analytic dataset

Variables in the **curated** SID export (`EXPORT_VARS <- "curated"`), produced by `R/run_SID.R`. Files: `HCUP_<ST>_sid_Data.csv` (per state) and `HCUP_AllStates_sid_Data.csv` (combined). Selection is tolerant (`any_of`), so a variable absent for a given state is simply omitted from that state's file.

SID captures the **inpatient** severity spectrum of AFF injuries. Cases admitted through the ED (`HCUP_ED == 1`) overlap with the SEDD population; direct admissions (`HCUP_ED == 0`) are unique to SID. Analysts combining SEDD and SID should account for this overlap.

As in SEDD, case identification and sector come from the ICD-10-CM → OIICS crosswalk, and **there is no occupational evidence score.** The retired `occ_score` / `aff_confidence` / `flag_human_*` variables are replaced by the `xwalk_*` family, which reads case status directly from the crosswalk's determination. The full `I10_DX*` array is also exported (by pattern) beyond the variables listed here.

## Identifiers

| Variable | Type | Description |
|---|---|---|
| `KEY` | chr | HCUP record identifier (kept as text). |
| `STATE` | factor | State abbreviation. |
| `AYEAR` | int | Discharge year. |
| `AMONTH` | int | Admission month (1–12); may be masked in some states. |

## Demographics

| Variable | Type | Description |
|---|---|---|
| `AGE_HARMONIZED` | num | Age in years, harmonized across states (grouped states (ME) set to HCUP age-band midpoints). |
| `age_group` | factor | General age grouping (= `age_group_ag`). |
| `age_group_ag` | factor | Agriculture age bands: ≤20, 21–40, 41–60, 61–80, 81+. |
| `age_group_fishing` | factor | Fishing age bands: ≤30, 31–60, 61+. |
| `age_group_forestry` | factor | Forestry age bands: ≤30, 31–60, 61+. |
| `FEMALE` | int | Sex: 1 = female, 0 = male. |
| `ZIPINC_QRTL` | int | Median household income quartile for patient ZIP (1–4). |

## Payer and record linkage

| Variable | Type | Description |
|---|---|---|
| `PAY1` | int | Primary expected payer (HCUP code). |
| `PAY1_X` | chr | Primary payer, state-specific detail. |
| `VisitLink` | chr | Verified person linkage ID (where available). |
| `DaysToEvent` | chr | Timing offset used with `VisitLink` for longitudinal linkage. |

## Inpatient clinical variables

| Variable | Type | Description |
|---|---|---|
| `LOS` | num | Length of stay (days). |
| `DIED` | int | In-hospital death: 1 = died, 0 = survived. |
| `ATYPE` | int | Admission type (HCUP code). |
| `ATYPE_label` | chr | Admission type, labeled (emergency, urgent, elective, …). |
| `HCUP_ED` | int | Admitted through the ED: 1 = via ED (overlaps SEDD), 0 = direct admission. |
| `encounter_class` | chr | Derived admission route label (ED-admitted vs. direct). |
| `TRAN_IN` | int | Transfer in indicator. |
| `TRAN_OUT` | int | Transfer out indicator. |
| `transfer_in` | int | Derived transferred-in flag. |
| `DISPUNIFORM` | int | Uniform discharge disposition. |
| `DRG` | int | Diagnosis-related group. |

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

> **Forestry caveat:** forestry is identified only weakly in these data; treat forestry counts as exploratory.

## Matched crosswalk diagnosis codes

| Variable | Type | Description |
|---|---|---|
| `dx1`, `dx2`, `dx3` | chr | The ICD-10-CM code(s) that triggered the crosswalk match. |

## Mechanism and intent

| Variable | Type | Description |
|---|---|---|
| `mech_1` | chr | Primary injury mechanism (CDC WISQARS / `icdpicr2`). |
| `intent_1` | chr | Primary injury intent. |

## HCUP injury and intent flags (DX_PR_GRPS, 2019–2022)

HCUP-provided injury classification flags; available from 2019 onward (absent for 2018). Each is 0/1.

| Variable | Type | Description |
|---|---|---|
| `I10_INJURY` | 0/1 | Record meets the HCUP injury definition. |
| `I10_INJURY_FALL` | 0/1 | Fall-related injury. |
| `I10_INJURY_MACHINERY` | 0/1 | Machinery-related injury. |
| `I10_INJURY_MVT` | 0/1 | Motor-vehicle-traffic injury. |
| `I10_INJURY_STRUCK` | 0/1 | Struck-by/against injury. |
| `I10_INJURY_CUT` | 0/1 | Cut/pierce injury. |
| `I10_INJURY_NATURE` | 0/1 | Nature/environmental injury. |
| `I10_INJURY_OVEREXERTION` | 0/1 | Overexertion injury. |
| `I10_INTENT_UNINTENTIONAL` | 0/1 | Unintentional intent. |
| `I10_INTENT_ASSAULT` | 0/1 | Assault intent. |
| `I10_MULTINJURY` | 0/1 | Multiple injuries present. |

## Comorbidity flags (DX_PR_GRPS, 2020–2022)

HCUP Elixhauser-style comorbidity software flags; available from 2020 onward. Each is 0/1.

| Variable | Type | Description |
|---|---|---|
| `CMR_CHF` | 0/1 | Congestive heart failure. |
| `CMR_DIAB_CX` | 0/1 | Diabetes with complications. |
| `CMR_DIAB_UNCX` | 0/1 | Diabetes without complications. |
| `CMR_HTN_CX` | 0/1 | Hypertension, complicated. |
| `CMR_HTN_UNCX` | 0/1 | Hypertension, uncomplicated. |
| `CMR_LUNG_CHRONIC` | 0/1 | Chronic pulmonary disease. |
| `CMR_OBESE` | 0/1 | Obesity. |
| `CMR_ALCOHOL` | 0/1 | Alcohol use disorder. |
| `CMR_DRUG_ABUSE` | 0/1 | Drug use disorder. |

## Injury severity (`icdpicr2`)

| Variable | Type | Description |
|---|---|---|
| `riss` | num | Injury Severity Score (ISS). |
| `niss` | num | New Injury Severity Score. |
| `maxais` | num | Maximum Abbreviated Injury Scale score. |
| `mxaisbr_H`,`_F`,`_C`,`_A`,`_E`,`_G` | num | Max AIS by body region (head, face, chest, abdomen, extremity, general/external). |
| `PmortTQP` | num | Predicted mortality, Trauma Quality Program model. |
| `PmortNIS` | num | Predicted mortality, NIS model. |

## Charges and costs

Inpatient `TOTCHG` inflation-adjusted to 2022 dollars (BLS CUUR0000SAM2). Charges are billed charges, not costs.

| Variable | Type | Description |
|---|---|---|
| `TOTCHG_2022` | num | Total inpatient charge, 2022 dollars. |
| `cost_peterson_attributable` | num | Mechanism-specific 12-month attributable medical cost (Peterson et al. 2021), 2022 dollars; **not** a charge. |
| `cost_source` | chr | Which cost measure applies: actual billed charges vs. Peterson attributable vs. unavailable. |

## OIICS crosswalk attributes (descriptive)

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
| `injury_bodyregion` | chr | Body region from the `I10_DX1` S/T prefix. |
| `injury_nature` | chr | Injury nature from the S/T prefix lookup. |
| `injury_nature_grouped` | chr | Grouped injury nature. |

# glean

*Identifying agriculture, forestry, and fishing (AFF) occupational injuries in HCUP data.*

This is an end-to-end pipeline written in the R programming language 
for identifying **agriculture, forestry, and fishing (AFF) occupational injuries** 
in HCUP State Emergency Department Databases (SEDD) and State Inpatient Databases (SID) and creating
analysis-read datasets that include derived quantities such as injury severity and cost estimates.

Cases are identified by applying an **ICD-10-CM → OIICS crosswalk** to raw HCUP records: 
every retained record is one the crosswalk matched to an AFF injury, and each is assigned a 
case determination (confirmed vs. suspected) and sector by the crosswalk, along with appropriate 
OIICS v3.02 codings. The pipeline then derives analytic variables — injury severity (ISS/NISS), encounter type, 
body region and mechanism, charges adjusted to 2022 dollars, and attributable cost estimates 
— and writes per-state and combined analytic datasets.

Developed by the New York Center for Agricultural Medicine and Health (NYCAMH) / Northeast Center for Occupational Health and Safety (NEC), 
Bassett Medical Center, Cooperstown, New York, under CDC-NIOSH Grant No. 2U54OH007542,
and maintained by L. E. Jones (laura.jones\@bassett.org).


--------

## ⚠️ Data security and the HCUP Data Use Agreement

**This repository contains code only. It contains no HCUP data, and none may be added to it.**

The HCUP Data Use Agreement prohibits redistribution of the state databases. Accordingly, you must supply your own licensed HCUP data, and you must never commit any of the following:

- raw HCUP ASCII files (`*.asc`) or the SAS load programs that ship with them,
- any processed case files (`*_cases.rds`, `*_cases.sas7bdat`, `*_cases.csv`),
- analytic output written under `Results/` (or wherever you point `OUTPUT_DIR`).

The included [`.gitignore`](.gitignore) is configured to keep these out of version control, and your machine-specific `config.R` (see Setup) is ignored as well. **Review `git status` before every commit.**

What *does* ship here: the pipeline code, the two OIICS crosswalk CSVs (in [`crosswalk/`](crosswalk/)), and a fully synthetic example (in [`example/`](example/)) that fabricates its own data at runtime.

---

## Requirements

- **R ≥ 4.1**
- R packages: `data.table`, `dplyr`, `tidyr`, `readr`, `stringr`, `haven`, and `icdpicr2` (injury severity scoring). The optional reporting scripts additionally use `officer`, `flextable`, `forcats`, and `scales`.

Sourcing `config.R` prints which required packages are missing and the `install.packages()` call to get them. All required packages, `icdpicr2` included, are on CRAN:

```r
install.packages(c("data.table", "dplyr", "tidyr", "readr", "stringr", "haven", "icdpicr2"))
```

You do **not** need SAS. HCUP SAS load programs are read only as fixed-width layout specifications.

---

## Repository layout

```
glean/
├── config_template.R        copy to config.R and edit for your machine
├── crosswalk/               ICD-10-CM -> OIICS crosswalk CSVs (ship with repo)
├── R/
│   ├── run_stage1.R         STEP 1  raw HCUP -> _cases files (applies crosswalk)
│   ├── run_SEDD.R           STEP 2  _cases -> SEDD analytic dataset
│   ├── run_SID.R            STEP 2  _cases -> SID analytic dataset
│   ├── state_config_SEDD.R  per-state SEDD settings
│   ├── state_config_SID.R   per-state SID settings
│   ├── load_hcup_ascii.R    Stage 0: read raw HCUP fixed-width ASCII
│   ├── stage1_apply_crosswalk.R   Stage 1: ICD-10 -> OIICS crosswalk match
│   ├── load_raw.R           raw CORE -> AFF cases (+ charges, dx/pr)
│   ├── build_aff_files.R    write the per-year _cases files
│   ├── LoadMe.R / LoadMe_SID.R    load/age/dedup helpers
│   ├── FlagMe.R             crosswalk determination, sector, injury variables
│   ├── Make_ISS.R           injury severity (icdpicr2)
│   ├── Compute_Costs.R      inflation adjustment, winsorizing, cost metrics
│   ├── Estimate_Costs.R / Estimate_Costs_Peterson.R   cost estimation
│   ├── OIICS_Lookups.R      OIICS code groupings
│   └── preprocess_me.R      Maine-specific charge-file preprocessing
├── reporting/               OPTIONAL summary-table generation (run separately)
├── example/                 synthetic end-to-end demo (no real data)
└── docs/                    data dictionaries
```

---

## Setup

1. **Copy the config template and edit it for your machine:**

   ```r
   file.copy("config_template.R", "config.R")   # config.R is git-ignored
   ```

   Open `config.R` and set the data/output paths in Section 1 — `HCUP_ROOT` (parent of your per-state folders), `RAW_DATA_ROOT` and `LOADPROG_DIR` (your raw HCUP files and their SAS load programs), and `OUTPUT_DIR`. `CODE_DIR` and `LOOKUP_PATH` are already set to paths relative to the repository root.

   > **Run R with the working directory set to the repository root** (the folder containing `config.R`, `R/`, and `crosswalk/`). The relative paths depend on it.

2. **Check the per-state settings** in `R/state_config_SEDD.R` and `R/state_config_SID.R` — years available, age coding, charge availability, and which states are SID-only. Each state's folder is derived from `HCUP_ROOT`.

3. **List the states you want** in `STATES_TO_PROCESS` (Section 5 of `config.R`).

---

## Running the pipeline

From the repository root, in R:

```r
# STEP 1 — build the _cases files from raw HCUP data (applies the crosswalk).
#          Safe to re-run: years already built are skipped.
source(file.path("R", "run_stage1.R"))

# STEP 2 — build the analytic datasets.
source(file.path("R", "run_SEDD.R"))   # emergency department
source(file.path("R", "run_SID.R"))    # inpatient
```

**Step 1 is the crosswalk.** For each state it reads the raw CORE ASCII, keeps only the records the OIICS crosswalk matches to an AFF injury, attaches charges and diagnosis/procedure groups, and writes one `{prefix}_{year}_cases` file per year into that state's folder.

**Step 2** reads those `_cases` files and produces per-state and combined analytic CSVs in `OUTPUT_DIR` (`HCUP_<ST>_sedd_Data.csv`, `HCUP_AllStates_sedd_Data.csv`, and the SID equivalents).

> **Already have pre-processed `_cases` files?** You can skip Step 1 and run Step 2 directly, as long as the files are named `{prefix}_{year}_cases.rds` (or `.sas7bdat`) in each state's folder.

### Variable export

`EXPORT_VARS` in `config.R` controls what the analytic CSVs contain:

- `"curated"` — the maintained analytic variable set plus the full `I10_DX*` array (see the data dictionaries in [`docs/`](docs/)),
- `"all"` — every column (~800),
- a character vector — exactly those variables.

---

## Try it without HCUP data

A self-contained demo fabricates a small raw CORE file and runs it through the whole crosswalk-first chain:

```sh
Rscript example/run_example.R
```

It generates synthetic records, applies the crosswalk, builds a `_cases` file, loads it back, and classifies the cases — then checks that only AFF records survive and that each sector and determination appears. See [`example/README.md`](example/README.md).

---

## Optional: summary tables

The scripts in [`reporting/`](reporting/) build Word-document summary tables (case determination, severity, charges, Peterson attributable costs) from an analytic dataset. They are **not** part of the core pipeline — run them separately on `sedd_combined` after Step 2. See the headers in `reporting/Make_Tables.R`.

---

## The crosswalk

Two CSVs in [`crosswalk/`](crosswalk/) map ICD-10-CM codes to OIICS attributes and an AFF case determination:

- `SingleICD10-OIICS3-2022-update.csv` — single ICD-10-CM codes that identify an AFF injury on their own.
- `MultipleICD10-OIICS3-2022-update.csv` — combinations of codes that together identify an AFF injury.

Case determination is read directly from the crosswalk's `Case Determination` field: `"1: true case, <Sector>"` → **confirmed**, `"2: traumatic/acute, suspected <Sector>"` → **suspected**. The pipeline does not apply any secondary occupational score; independent validation of the crosswalk is performed separately against markers the crosswalk does not use (see the methods paper).

> **Forestry** is identified only weakly in these data (no distinct occupational-forestry mechanism code; forest *location* has low specificity). Forestry counts should be read as exploratory.

---

## Citation

If you use glean, please cite the top 3:

1. **The glean pipeline paper:**
   Jones LE, Hansen-Ruiz CS, Krupa N, Scott E. *Identifying agriculture, forestry, and fishing injuries in hospital data: an updated ICD-10-CM–to–OIICS-v3 crosswalk and analytic dataset pipeline for producing analytic datasets from Healthcare Cost and Utilization Project (HCUP) records.* Submitted to *Injury Epidemiology: Methodology*, December 2026.

2. **ICDPIC-R** — injury-severity scoring (the `icdpicr2` package):
   Clark DE, Black AW, Skavdahl DH, Hallagan LD. *Open-access programs for injury categorization using ICD-9 or ICD-10.* Inj Epidemiol. 2018;5(1):11. (Run `citation("icdpicr2")` in R for the current package reference.)

3. **Peterson et al.** — attributable cost estimates:
   Peterson C, Xu L, Florence C. *Average medical cost of fatal and non-fatal injuries by type in the USA.* Inj Prev. 2021;27(1):24–33.

4. **Applications paper:***
  Ding Y, Jones LE, Scott, E. 2026. *Farming injuries in New York state: injury mechanism, severity, emergency department charges and age*.
   *American Journal of Industrial Medicine*, 2026: 1-8.  DOI:  10.1002/ajim.70169


*Developed by the New York Center for Agricultural Medicine and Health (NYCAMH) / Northeast Center for Occupational Health and Safety (NEC) at Bassett Medical Center, Cooperstown, New York, with support from CDC-NIOSH Grant No. 2U54OH007542.*


## License

Apache License 2.0 — see [LICENSE](LICENSE). Attribution for redistribution is in [NOTICE](NOTICE), and each source file carries the standard Apache header.

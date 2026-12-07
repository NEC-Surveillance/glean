# Synthetic end-to-end example

This folder demonstrates the AFF pipeline on **entirely fabricated data**, so it runs with no HCUP license and nothing restricted on disk.

```sh
Rscript example/run_example.R
```

Needs only `data.table`, `dplyr`, `tidyr`, `readr`, `stringr`, and `haven` (the cost/ISS steps, which need `icdpicr2`, are not exercised here).

## What it does

`make_example_data.R` writes a synthetic HCUP-style CORE file (and its own layout-spec SAS load program) into a temporary directory, in the exact folder structure the raw loader expects. The records are invented; the only real content is a handful of ICD-10-CM codes chosen so the crosswalk produces a match of each sector and determination, alongside non-AFF codes that should be filtered out.

`run_example.R` then runs the real crosswalk-first chain in miniature:

1. **Stage 1** — read the raw CORE and apply the OIICS crosswalk, writing a `_cases` file (`build_aff_files`).
2. **Load** — read the `_cases` file back (`load_all_years`).
3. **Classify** — attach crosswalk determination, sector, and injury variables (`FlagMe`).

It prints a flag summary and runs a set of checks (only AFF records survive the filter; each sector and determination is present; the pediatric flag is set), exiting non-zero if any fail — so it also serves as a smoke test.

## Nothing here is real HCUP data

No HCUP data and no HCUP SAS load program is included or redistributed. Everything the example reads is generated at runtime under the session's temp directory and is never written into the repository.

---
name: carob-test-and-submit
description: >-
  Test a Carob script in a clean R session, triage `carobiner::write_files()`
  messages and R warnings, write header comment blocks, decide when to reject a
  dataset, touch the script for `build_carob.bat`, and prepare commits and PRs.
  Use when testing, finalizing, rejecting, or submitting a Carob script.
---

# Carob Testing, Header Comments & Submission

## 1. Test in a Clean R Session

```r
devtools::load_all("<root>/carobiner")
carob_script <- NULL; source("scripts/<group>/<dataset_id>.R")
carob_script(path = "<root>/carob/carob")
```

## 2. Review `write_files()` Messages & R Warnings

Review each message from `carobiner::write_files()`: fix real errors, and explain the rest (many are false positives):

- **`missing variables`**: add a real value if available; otherwise omit the column and note it in `notes` (never add empty `NA`/`""` placeholder columns). A message about `carob_contributor` is expected until the human fills it in.
- **`unknown variables`**: map to terminag if a term exists (see `carob-vocabulary`), or keep meaningful new variables with plain descriptive names (no trailing `_`) and document them in the `## NEW VARIABLES` comment block.
- **`out of bounds`**: fix unit or calculation errors; **never set real outliers to `NA`** (but see "Very small areas" in `carob-survey` for per-hectare values) — keep them and, when many values are out of bounds, check *why* (few plots, median outside terminag limit, or treatment-driven) and state it in one short `issues` line.
- **`bad datatype` / `empty` / `untrimmed`**: coerce explicitly and clean with `trimws()`.
- **`NA detected`**: investigate and fix; never drop rows merely to silence it.
- **`invalid terms`**: fix spelling/case variants; keep meaningful missing vocabulary values and list them in `## NEW VALUES` (do not replace with `"none"`/`"unknown"`). Join multiple values with `";"` even if `multiple_allowed = "no"`. Use `"unknown"`, `"none"`, `"mixture"` only literally.
- **Zero R warnings (especially `NAs introduced by coercion`)**: fix missing-value markers via `na.strings` / `na` at read time, or repair dirty strings (month names, embedded units, mixed units) before coercing. Never use `suppressWarnings()`, `suppressMessages()`, `options(warn=-1)`, `try()` swallowing, or numeric-only regex filters (`grepl("^[0-9.]+$", x)`) to hide warnings. Every remaining warning must be unavoidable and explained in `#` and `issues`.

## 3. `issues`, `notes`, and Header Comment Blocks

Record **`issues`** and **`notes`** as multi-line character strings inside `carob_script()` right after the abstract and before `uri <-`, and pass them to `carobiner::write_files(..., issues=issues, notes=notes)` (omit whichever is empty — never create empty `issues <- ""` or `notes <- ""` variables):

```r
issues <- "
	Verify whether groundnut yield (GNGrYd) is shelled seed or unshelled pods.
	Cam coordinates are assumed near Bema based on the paper; verify actual site location.
"

notes <- "
	Celaya (Set 1) lacked coordinates; assigned town centroid (geo_from_source = FALSE).
	NOT PROCESSED
	aux_sheet.xlsx: derived summary ratios already computable from d.
"
```

Draw a sharp line between **`issues`** (unresolved problems in the data or open questions needing human judgment) and **`notes`** (what was done to process the data). Keep each `issues` and `notes` entry to **one short line (~15 words)** indented with a single tab — never wrap a point across two lines (put detailed evidence in `#` code comments):

- **`issues`** *(string variable passed to `write_files()`, unresolved problems only)*: succinct **unresolved** data problems or open decisions that still need human judgment (e.g. suspected raw-data errors kept as reported, ambiguous units/treatments, unresolved source contradictions, paywalled papers preventing verification, unlocated sites left without coordinates). Group similar problems (e.g. all likely data errors) into one line. Do **not** list resolved processing actions here — assigning missing/erroneous coordinates, fixing verifiable typos, standard conversions, and simply-unreported items belong in `notes`, never `issues`. Omit raw `write_files()` output.
  - Good `issues` examples (genuinely unresolved):
    - `S_fertilizer includes the S in SSP (12%), not mentioned in the papers. Keep?`
    - `Likely data errors, kept as reported: grain K up to 97 mg/g, negative residue P.`
    - `Paper reports 60 kg/ha P and K without stating elements vs oxides; left NA.`
  - Should be **`notes`** (not `issues` — resolved actions explaining what was done):
    - `Celaya (Set 1) and Nueva Concepcion (Set 7) lacked coordinates; assigned town centroids (geo_from_source = FALSE).`
    - `Set 6 printed ocean coordinates (31°7' N, 30°48' W); replaced with Celaya coordinates and elevation = NA.`
    - `Fumesua planting date 2007-07-04 swapped to 2007-04-07 (DD/MM typo, harvest 2007-08-16).`
  - Bad example (too long, mixes detailed evidence):
    - `ground_cover is 106.5% for plot 55 on 2000-02-04 (164 of 154 grid points), likely a recording error; kept.`
- **`notes`** *(string variable passed to `write_files()`, what was done to the data)*: brief summary of how the script processes the raw data — georeferencing missing/corrupt coordinates, fixing verifiable raw-data date/spelling typos, non-obvious mapping decisions, standard conversions, required variables not reported in the dataset (`MISSING`), possibly relevant raw columns/sheets/files left out and why (`NOT PROCESSED`, skipping purely administrative or already-used columns), and dataset quirks. Omit obvious code narration and **never** write script-editing changelogs (e.g. "Changed X to Y" or "Fixed previous script").

Keep these blocks as **top-of-file `#` comments** (above `carob_script <- function(path)` — do **not** move them into `notes`):

- **`## NEW VARIABLES`** *(most important, comment block)*: new column names only (meaning + unit; do not add `(checked ...)` notes).
- **`## NEW VALUES`** *(most important, comment block)*: unmatched categorical values kept in existing controlled-vocabulary columns (column name, value, and meaning; do not add `(checked ...)` notes).
- **`## DUPLICATE`** *(if applicable, comment block)*: name a dataset in `_duplicates/` that has the same data, or an overlap that still needs a decision of the user. Describe marked records in `notes` instead (see `carob-duplicates`).

Formatting rules:
- Do not refer to `issues` by number in code comments.
- Put non-trivial comments on their own line above the code.

## 4. Fresh-Eyes Check & Final Self-Check

First, re-inspect the raw files with fresh eyes as if you had not read the paper:
- Any files, sheets, or documents not used, and why?
- Typos in dates or years, or dates in the wrong order?
- Labels, units, or treatment names that disagree between sources?
- Columns calculated from other columns rather than measured?
- Rows, variables, or records silently dropped or left out without a reason?

Then verify before handing off:
- No assumed `irrigated`, `on_farm`, or `season` ("implied" is not "stated").
- Paper-only constants are restricted to the exact rows reported.
- `treatment_vars`, `response_vars`, and `## NEW VARIABLES` match the exact column names in `d` (`treatment_vars = "none"` for surveys and `soil_samples`), and every computed column actually lands in `d`.
- Integrity checks passed: key match and row counts after merges, `setdiff()` after lookups/recodes, `anyDuplicated()` on `plot_id` and `long` keys.

## 5. Post-Test Touch (`build_carob.bat`)

`build_carob.bat` runs `carobiner::make_carob(..., cache=TRUE)`, skipping scripts whose `data/clean/` output is newer than the `.R` file. After the **final** test run of any modified script in `scripts/<group>/`, touch it so its `mtime` is newer than the test output (exempt: `_todo/`, `_draft/`, `_pending/`, `_rejected/`, `_duplicates/`, `_AI/`):

```powershell
(Get-Item <path-to-script.R>).LastWriteTime = Get-Date   # Windows PowerShell (or `touch` on Unix)
```

## 6. Folders, Rejecting Datasets & PR Conventions

- **Folders**:
  - `scripts/_draft/<group>/` — work in progress
  - `scripts/<group>/<dataset_id>.R` — finished scripts (compiled by `make_carob()`)
  - `scripts/_rejected/<group>/` — rejected datasets
  - `scripts/_duplicates/<group>/` — datasets of which the records are in other datasets
  - `scripts/_AI/_rejected/` — auto-rejected queue
  - Do **not** add new files to `_pending/` — use `_rejected/` instead.
  - Move finished scripts out of `_draft/`, and always use `git mv` (never delete) when moving files out of `_todo/`.
- **Rejecting datasets**: move to `scripts/_rejected/<group>/` and add a clear `## REJECTED` reason in the script header if:
  - Data are unreadable
  - Data were collected in a lab/greenhouse rather than field (exception: greenhouse variety-trait experiments are OK)
  - Treatment variables or randomization keys are missing from the data
  - Surveys lack quantitative georeferences
  - Both location and planting date are missing
  Explain why in the PR.
- **Duplicate datasets**: if practically all records are in other datasets (not if only some are), move to `scripts/_duplicates/<group>/` instead, with the other dataset(s) under `## DUPLICATE` in the script header (see `carob-duplicates`).
- **Commits & PRs**:
  - One dataset per PR (plus the marks in the other script if there are duplicates) on a branch named after the script; push review fixes to the same PR/branch.
  - Commit message: `<new|edited> <group> script <uri>`.
  - PR message: very succinct — 1 line per `issues` / `## NEW VARIABLES` / `## NEW VALUES` item (or `_rejected` / `_duplicates` reason) plus remaining `write_files()` messages and why acceptable; no boilerplate.

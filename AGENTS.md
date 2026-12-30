# Instructions for writing Carob data-processing scripts

Read this file fully before starting, plus:
- Contributor guidelines: <https://carob-data.org/contribute/guidelines.html>
- Example walkthrough: <https://carob-data.org/contribute/example.html>
- The starter script that `carobiner::draft(uri, path, group)` writes (see Section 1) and several finished scripts in the target `scripts/<group>/` (e.g. `scripts/varieties_sorghum/doi_10.7910_DVN_SMGA6L.R`, `scripts/agronomy/`, `scripts/survey/`).

## Core principles

- **Do NOT guess silently.** If you get stuck on *what* a value should be (not *how* to code it), leave a clear `#` comment in the code and add a line to `issues`. It is better not to "fix" something (and leave a comment about it) than to introduce new errors based on guesswork. Keep **`issues`** strictly for **unresolved** problems in the data or open decisions needing human judgment; explain **what was done** (resolved fixes, georeferencing, conversions, missing unreported variables, and unprocessed files/columns) in **`notes`**.
- **Record `issues` and `notes` as string variables passed to `write_files()`**: inside `carob_script()`, right after the abstract and before `uri <-`, define `issues <- "\n\t...\n"` and/or `notes <- "\n\t...\n"` (omit whichever is empty) and pass them to `carobiner::write_files(..., issues=issues, notes=notes)`. Put missing unreported variables and `NOT PROCESSED` items inside `notes`. Keep **`## NEW VARIABLES`** (as well as `## NEW VALUES` and `## DUPLICATE`) as top-of-file `#` comment blocks.
- **Preserve all critical information.** It is of fundamental importance that no critical information is lost to analyze the data as intended. Resist simplifying the data to the point where relevant information may be lost. Do not leave variables/values out because they are not in terminag. Only leave them out if they cannot be standardized (e.g. per plot data if plot size is unknown, or per plant data if plant density is unknown) or are intermediate variables.
- **Keep records that are also in another dataset**, and mark them; they are dropped when the datasets are compiled. Only the script of a dataset that is practically 100% duplicated is moved to `scripts/_duplicates/`. See `carob-duplicates`.
- **Do not make things look good** — do not leave things out, or fudge. Scripts must cover the data fully; if new variables are needed, or if values do not look good, so be it.
- **Review each message from `carobiner::write_files()`** — fix real errors, and explain the rest (many are false positives).
- **Do not delete files in `_todo/`** — when moving to destination folder, rename with `git mv` and `git add` to preserve history.

### Mandatory human review (agent obligation)

The **human author** must review **every line of code**, **`issues` / `notes`**, and **every comment** (`#`, `## DUPLICATE`, `## NEW VARIABLES`, `## NEW VALUES`) before submitting. Whenever you deliver or hand off a Carob script (draft finished, moved to `scripts/<group>/`, or PR ready), you **must** tell the human clearly and explicitly — never soft-pedal or skip:

> Before you submit: you must personally read every line of code and every comment in this script. Do not trust AI output. Only after that review, fill in `carob_contributor` and submit the PR.

---

## Skills (read on demand)

Detailed procedures live in `.agents/skills/`. Read the relevant skill whenever its topic applies:

| Skill | When to read |
|---|---|
| `carob-vocabulary` | Looking up terminag variables/values, naming new variables, formatting strings/delimiters |
| `carob-units-conversions` | Converting yield/moisture, fertilizer, tissue uptake, dates, prices, per-plot/per-plant values, or numeric sentinels |
| `carob-yield-stand` | Yields adjusted for missing plants (`yield_adj`), numbers of plants planted or harvested (`plants_lost`, densities), and which area was harvested |
| `carob-georeferencing` | Assigning, verifying, or parsing site coordinates and GADM `adm1`–`adm4` names |
| `carob-long-format` | Repeated observations over time/stages/DAP, soil profile depths, split applications, or timed irrigation (`long`) |
| `carob-weather` | Weather-station scripts (`scripts/weather/`) or companion weather time series (`wth`, hourly aggregation) |
| `carob-intercrops` | Intercrops, crop mixtures, or sequential rotations |
| `carob-survey` | Household, farm, or field survey scripts (`scripts/survey/`), multi-module merges, ODK codebooks |
| `carob-duplicates` | Records that are also in another dataset: marking them, moving full duplicates to `_duplicates/`, `compile_carob()` messages about duplicates |
| `carob-test-and-submit` | Testing in R, triaging `write_files()` messages/warnings, header blocks, rejecting datasets, post-test touch, and PRs |

---

## 1. Script structure & workflow

Each script defines one function `carob_script <- function(path)` that downloads one dataset (`data/raw/<group>/<dataset_id>/`), builds a tidy `data.frame` `d` (plus optional `long` / `wth` tables) following **terminag**, attaches `meta`, and writes output via `carobiner::write_files(path, meta, d)`.

- **One dataset = one script = one PR.** (Exception: marking duplicates also changes the script of the other dataset.)
- **Tiers**: tier 1 is the standardized individual datasets (`data/clean/`); tier 2 is the compilation by group, without the duplicates between datasets (`data/compiled/`, made with `carobiner::compile_carob()`); tier 3 is collections made from tier 2 (`carobiner::make_tier3()` and the scripts in `tier3/`, see `tier3/README.md`). Scripts in `scripts/` make tier 1 data.
- **Filename**: `yuri::simpleURI(uri)` with `/` → `_` (e.g. `doi:10.7910/DVN/SMGA6L` → `doi_10.7910_DVN_SMGA6L.R`), saved in `scripts/<group>/`. `path` is the carob repo root (e.g. `"C:/github/carob/carob"`).

Workflow:
1. Run `carobiner::on_github(uri)` to avoid duplicating finished scripts, and study existing scripts in `scripts/<group>/`. If some or all of the records are also in another dataset, follow `carob-duplicates`, and tell the user.
2. Bootstrap with `carobiner::draft(uri, path, group)` (writes starter to `scripts/_draft/<group>/`). If `draft()` or `get_metadata()` fails from a package error, stop and report it — never patch `carobiner` or hack around it.
3. Inspect `ff`: list files, read data sheets, codebooks, and all bundled text documents (Word, PDF, etc.), plus spreadsheet formulas, cell comments, and footer blocks. If files are exact copies or older versions of other files, use the newest and note it in `notes`.
4. Locate and crosscheck the associated publication (even if not in metadata — comment if you found it); read its Methods (Section 3) or note if paywalled and ask for access.
5. Fill `meta` (Section 2), map columns/units into `d` (+ `long`/`wth`), georeference sites, and set housekeeping variables (`trial_id` per location × season for experiments; for surveys see `carob-survey`; `on_farm`, `is_survey`, geography, `yield_part`).
6. Test in a clean R session, resolve R warnings, review each `write_files()` message (fix real errors, explain the rest), finalize header comments, and move out of `_draft/` (`carob-test-and-submit`).
7. **Post-test touch**: after the final test of any modified script in `scripts/<group>/`, update its `mtime` so `build_carob.bat` (`cache=TRUE`) rebuilds it (exempt: `_todo/`, `_draft/`, `_pending/`, `_rejected/`, `_duplicates/`, `_AI/`).

---

## 2. Metadata (`carobiner::get_metadata`)

Copy the dataset **title and abstract** verbatim into the quoted string near the top of `carob_script()`.

```r
meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
	data_organization = "PURDUE",
	publication = NA,                     # paper DOI/reference or NA (never "")
	project = NA,
	design = NA,                          # only if stated by source
	data_type = "on-farm experiment",     # "experiment", "on-farm experiment", "survey", "compilation", ...
	treatment_vars = "variety",           # ";"-separated varied treatment columns in d ("none" for surveys)
	response_vars = "yield;plant_height", # ";"-separated measured outcome columns
	carob_contributor = NA,               # leave for the human author
	carob_LLM = "Model & version",
	carob_date = "2026-07-17",            # YYYY-MM-DD first written (use "202?-??-??" inside _todo/)
	carob_completion = 80                 # estimated % of relevant raw variables processed
)
```

- Use `NA`, never `""`, for absent fields. Do not guess unreported metadata or invent `design`; keep `design` concise (e.g. `"on-station: RCBD; on-farm: incomplete blocks"`).
- Get `data_type`, `group`, and `design` right (observational data are `"survey"`, not `"experiment"`; variety trials go in `varieties_*`, not `agronomy`).
- **Treatments vs. responses**: every `treatment_vars` entry must exist in `d` with `>1` non-missing value (experimenter-varied factor); `response_vars` are measured outcomes. Blanket management applied to all plots is neither. Surveys and `soil_samples` have no treatments: use `treatment_vars = "none"`.
- **`related_to`** (only if applicable, otherwise leave it out): names datasets whose records can be **merged** with the records in this one, e.g. crop cuts and soil samples from the same farms. Do **not** use it for datasets that are merely similar or from the same project.
	- Format: `"<role>:<dataset_id>"`, `";"`-separated, e.g. `related_to = "soil:doi_10.7910_DVN_C6DIIC"`. The role says what the other dataset adds (`soil`, `agronomy`, `survey`, `weather`, ...).
	- Also use it, with the role `overlaps`, for datasets that contain some of the same records (e.g. `"overlaps:doi_10.7910_DVN_C6DIIC"`). The records themselves must be marked as well (see `carob-duplicates`).
	- For datasets to merge, check that the records actually match, keep the linking key (e.g. `hhid`, `trial_id`, `sample_id`) in `d`, and name that key in `notes`. Do not merge the other dataset in the script itself; that is done in tier 3.
- **`carob_contributor`** must be a real person — never an AI/LLM, placeholder, or GitHub handle. Leave it `NA` for the human; a `write_files()` message about it is expected until the human fills it in. Record your model name & version in `carob_LLM`.
- **`carob_date`**: set/keep `"202?-??-??"` when writing or editing scripts in `scripts/_todo/` (use `"YYYY-MM-DD"` only outside `_todo/`). When a finished script is moved out of `_todo/`, replace `"202?-??-??"` with the date of that move; do not change a date that is already complete.
- **`carob_completion`**: estimated % of relevant variables processed (exclude intermediate variables like weight per plot and variables derived from other variables).

---

## 3. Associated publication

Always also open companion papers bundled with the data (`ff`) and published papers that use the data. Papers may report variables in the **Methods** (and study-area/supplementary sections) that are not in the data files: coordinates/sites, dates, fertilizer, irrigation, spacing, `on_farm`, design, units, `yield_part`. Confirm that reported means align with the data.

- Hard-code paper-only constants with a `#` comment citing Methods (apply only to the relevant subset).
- If paper and data disagree on measured values, keep the data and note the discrepancy in `issues`.
- If a paper is paywalled, stop and ask for the PDF with the full reference, DOI, and what is needed. If unavailable, omit missing variables and note them in `notes`.

---

## 4. Coding style & core data rules

- **Strict `f`–`r`–`d` layout**: keep `# R script for "carob"` and `# license: GPL (>=3)` at the top.
	- List all `f`s first (used data files only), then all `r`s (`r1a`, `r1b`, … per sheet with short descriptions), then `d`s (`d1a` from `r1a`, `d1long` if split), assembling final `d`/`dlong`/`wth` only right before `write_files()`. Do not mutate `r`.
- **Reading Excel files**:
	- Prefer `carobiner::read.excel(f, ..., fix_names=TRUE)` (with `na.strings` / `na`, `skip`, or `carobiner::read.excel.hdr()` for multi-row headers) over custom sheet-reading wrappers.
	- For messy Excel columns mixing dates, text, and numbers, pass `col_types = "text"`, inspect the actual non-numeric strings, and handle interpretable entries explicitly before coercing.
	- Never hide warnings with `suppressWarnings()` or generic regex-filter helpers (`num()`).
- **No positional lookups across tables**: do not index another `r` inside `d` — build a separate `d` and `merge()` on a key. Do not join tables by row order, except in trivial cases (e.g. two sheets that list the same plots in the same order, with equal row counts and matching shared columns).
- **Map variables inside `data.frame()`**:
	- Map direct `r$... -> d$...` conversions inside `data.frame(...)` (one line per variable).
	- Inline simple single-use expressions directly inside `data.frame(...)` rather than binding one-off temporary variables (`fresh`, `dry`) beforehand. Only pre-compute a local variable when it is reused across multiple columns (e.g. `area`) or too complex for a single line (e.g. multi-step `moist`).
	- Reserve later `d$... <-` lines for constants, housekeeping, multi-column derivations, or cleanup.
- **Minimal dependencies**: avoid packages other than `carobiner`. Always use `pkg::fun()`, never `library()` / `require()`.
- **Prefer `carobiner::` helpers over custom per-script functions** whenever applicable — e.g. `carobiner::dms_to_dd()` (DMS coordinates), `carobiner::parse_dates()` (dates and Excel serials), `carobiner::read.excel()` / `read.excel.hdr()` / `read.dta()`, `carobiner::fix_name()`, `carobiner::replace_values()`, `carobiner::change_names()`, and `carobiner::bindr()`.
- **Custom helper functions**:
	- Avoid unnecessary plumbing helpers (`rd()`, `num()`, `join()`, `prefix()`, `sumNA()`).
	- Only add a helper function for a significant reduction in script length, placed directly above the `d` where it is first used — never before the reads — with a `#` comment explaining its purpose.
- **Style**: indent with **tabs** and use Unix (LF) line endings. One operation per line where reasonable. Do not read unused files in the final script.
- **Write for the actual dataset, not hypothetical variants**: never add defensive `if (is.null(long) || nrow(long) == 0)` branches around `write_files()` or `if (all(is.na(...)))` cleanup loops.
- **Process all interpretable, non-redundant variables.** Never add empty placeholder columns (`NA` or `""`) to silence `missing variables` — omit genuinely unavailable required variables and note them in `notes`. A missing unit alone is not a reason to omit a column: use the most reasonable unit given the values, the paper, and typical ranges, comment the assumed unit, and add a line to `issues` if it remains uncertain. Omit a column only if its values do not make sense given the unit provided, or given any reasonable guess for the unit, or if it cannot be standardized for another reason (e.g. per-plot data without plot size). List possibly relevant unprocessed columns/sheets/files under `NOT PROCESSED` in `notes` (never under `## NEW VARIABLES`).
- **Keep management-history rows** (e.g. compost/cover-crop plots with `NA` yield in year 1); drop only rows with no measurements and no management history.
- **Explicit treatment variables**: every treatment factor must be its own interpretable column (never buried only in `treatment`), even when terminag lacks a term (propose a clear new variable name).
- **Integrity checks**: verify key match and row counts after merges, check `setdiff()` after lookups/recodes, and check `anyDuplicated()` on `plot_id` and `long` keys. In the trivial cases where joining by row order is allowed, verify that row counts are equal and that shared columns (plot size, treatment) agree row-by-row across every file.

---

## 5. Group-specific notes

- **`varieties`**: set `treatment = variety`, `variety_pedigree`, `variety_type` (check abstract), put checks/testers and variety descriptions (maturity class, resistance, colour) in `variety_traits`; densities = `10000 * as.numeric(count) / as.numeric(plot_area)`.
- **`survey`**: see the `carob-survey` skill (`data_type = "survey"`, `is_survey = TRUE`, `treatment_vars = "none"`, unique `hhid` if there are households, merge multi-module and parcel + household tables).
- **`soil_samples`**: observational field soil survey (`data_type = "survey"`, `is_survey = TRUE`, `treatment_vars = "none"`); focus on soil vars and `sample_id`, still set `on_farm` and geography; nutrients in ppm (mg/kg). Convert from kg/ha with `ppm = kg_ha * 10 / (BD * depth)`, where `BD` is the bulk density in g/cm³ and `depth` the thickness of the sampled layer in cm (e.g. `kg_ha / 1.95` for 15 cm at 1.3 g/cm³). Use the reported depth and bulk density where available, and comment any assumed value.
- **`pest_disease`**: set `stress` (e.g. `"pests;disease"`, and also for drought/stress trials) and terminag incidence/severity/score variables. Code **Striga** as a weed (`weed_density` in plants/ha for emerged counts, `weed_species`, `weed_severity` for damage rating, `striga_trial`, `striga_infected` — set `FALSE` on non-infested companion trials), not `pest_*`.

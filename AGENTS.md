# Instructions for writing Carob data-processing scripts

Read this file fully before starting, plus:
- Contributor guidelines: <https://carob-data.org/contribute/guidelines.html>
- Example walkthrough: <https://carob-data.org/contribute/example.html>
- `scripts/_template.R` (note template typo: `fertlizer_type` → `fertilizer_type`) and several finished scripts in the target `scripts/<group>/` (e.g. `scripts/varieties_other/doi_10.7910_DVN_SMGA6L.R`, `scripts/agronomy/`, `scripts/survey/`).

Core principles:
- **Do NOT guess silently.** If you get stuck on *what* a value should be (not *how* to code it), leave a clear `#` comment in the code and add a line to `## ISSUES`. It is better not to "fix" something (and leave a comment about it) than to introduce new errors based on guesswork.
- **Preserve all critical information.** It is of fundamental importance that no critical information is lost to analyze the data as intended. Resist simplifying the data to the point where relevant information may be lost. Do not leave variables/values out because they are not in terminag. Only leave them out if they cannot be interpreted (per plot data) or are intermediate variables.
- **Do not make things look good** — do not leave things out, or fudge. Scripts must cover the data fully; if new variables are needed, or if values do not look good, so be it. 
- **Accept the messages from carobiner::write_files** — look at them as they may point to an error. But many are false positives and accept these
- **Do not delete files in `_todo/`** — rename with `git mv` to preserve history.

### Mandatory human review (agent obligation)

The **human author** must review **every line of code** and **every comment** (`#`, `## ISSUES`, `## NEW VARIABLES`, `## MISSING`, `## NOTES`, `## NOT PROCESSED`) before submitting. Whenever you deliver or hand off a Carob script (draft finished, moved to `scripts/<group>/`, or PR ready), you **must** tell the human clearly and explicitly — never soft-pedal or skip:

> Before you submit: you must personally read every line of code and every comment in this script. Do not trust AI output. Only after that review, fill in `carob_contributor` and put the attestation sentence in the PR.

---

## 1. Script structure & naming

Each script defines one function `carob_script <- function(path)` that downloads one dataset (`data/raw/<group>/<dataset_id>/`), builds a tidy `data.frame` `d` (plus optional `long` / `wth` tables) following **terminag**, attaches `meta`, and writes output via `carobiner::write_files(path, meta, d)`.

- **One dataset = one script = one PR.**
- **Filename**: `yuri::simpleURI(uri)` with `/` → `_` (e.g. `doi:10.7910/DVN/SMGA6L` → `doi_10.7910_DVN_SMGA6L.R`), saved in `scripts/<group>/` (`agronomy`, `varieties_*`, `survey`, `soil_samples`, `pest_disease`, ...).
- `path` is the carob repo root (e.g. `"C:/github/carob/carob"`).

---

## 2. Vocabulary (`terminag` & `carobiner`)

- Allowed variable names, types, bounds, and categorical values live in **terminag** (<https://github.com/controvoc/terminag>). Do **not** edit terminag here, and do **not** assume a git clone sits next to `carob`.
- `carobiner` reads terminag via `vocal` (default `"github:controvoc/terminag"`, pointer in `<user_data_dir()>/.carob/voc`) into a per-user cache:
  ```
  <rappdirs::user_data_dir()>/.vocal/controvoc/terminag/
      variables/variables_<group>.csv   # names, types, valid_min/valid_max, vocab key
      values/values_<name>.csv          # accepted categorical values
      sha.txt                           # cached upstream commit
  ```
  (`C:\Users\<you>\AppData\Local\...` on Windows, `~/Library/Application Support/...` on macOS, `~/.local/share/...` on Linux). Prefer reading the cached CSVs directly; in R you can also use `vocal::accepted_variables()`, `vocal::accepted_values("crop")`, `carobiner::carob_vocabulary()`.
- **Search both `name` and `description`** across all `variables_*.csv` with synonyms before creating a new variable or putting something in `## NOT PROCESSED` — especially easy-to-miss families (`*_trial`, `*_used`, `*_times`, `*_dap`, `*_cost`, `*_labour`, organ-specific `grain_*`/`tuber_*`/`leaf_*`/`root_*`/`residue_*`, and method variants like `soil_pH_CaCl2`/`soil_pH_KCl`).
- **Required variables** (and `NAok`) live in `carobiner`'s `terms/required_variables.csv`, which `write_files()` checks.

---

## 3. Workflow

1. Run `carobiner::on_github(uri)` before drafting to avoid duplicating finished scripts, and study existing scripts in `scripts/<group>/`.
2. Bootstrap with `carobiner::draft(uri, path, group)` (writes starter to `scripts/_draft/<group>/`).
3. Inspect `ff`: list files, read data sheets, codebooks, and all bundled text documents (Word, PDF, etc.) in the downloaded data folder, plus spreadsheet formulas, cell comments, and footer blocks (which often specify moisture standardization, abbreviations, or site management). If files are exact copies or older versions of other files, use one (the newest) and say so in `## NOTES`.
4. Locate and crosscheck the associated publication (even if not in metadata — comment if you found it); read its Methods (Section 8) or note if paywalled and ask for access.
5. Fill `meta` (Section 4), map columns/units into `d` (+ `long`/`wth`, Sections 5–7), and set housekeeping variables.
6. Test in a clean R session and resolve all `write_files()` messages and R warnings (Section 9).
7. Move the finished script to `scripts/<group>/` (Section 10) and touch published scripts after the final test (Section 9).

---

## 4. Metadata (`carobiner::get_metadata`)

Copy the dataset **title and abstract** verbatim into the quoted string near the top of `carob_script()`.

```r
meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
    data_organization = "PURDUE",
    publication = NA,                 # paper DOI/reference or NA (never "")
    project = NA,
    design = NA,                      # only if stated by source
    data_type = "on-farm experiment", # "experiment", "on-farm experiment", "survey", "compilation", ...
    treatment_vars = "variety",       # ";"-separated varied treatment columns in d
    response_vars = "yield;plant_height", # ";"-separated measured outcome columns
    carob_contributor = NA,           # leave for the human author
    carob_LLM = "Model & version",
    carob_date = "2026-07-17",        # YYYY-MM-DD first written
    carob_completion = 80,            # estimated % of raw variables processed
    carob_effort = 0                  # 0 for new scripts; do NOT change when editing existing scripts
)
```

- Use `NA`, never `""`, for absent fields. Do not guess unreported metadata or invent `design`.
- Get `data_type`, `group`, and `design` right (observational data are `"survey"`, not `"experiment"`; variety trials go in `varieties_*`, not `agronomy`).
- **Treatments vs. responses**: every `treatment_vars` entry must exist in `d` with >1 non-missing value (experimenter-varied factor); `response_vars` are measured outcomes. Blanket management applied to all plots is neither.
- **`carob_contributor`** must be a real person — never an AI/LLM, placeholder, or GitHub handle. Leave it for the human; record your model name & version in `carob_LLM`.
- **`carob_effort`**: set `0` on new scripts; never modify it when editing existing scripts.
- **`carob_completion`**: estimated % of relevant variables processed; all variables are relevant except intermediate variables (e.g. weight per plot) and variables derived from other variables.

---

## 5. Building `d`, style, `long`, and `wth`

### Reading & coding style
- Read input files into `r` (`r1`, `r2`, ...); do not mutate `r`. Pass `na.strings` / `na`, `skip`, or use `carobiner::read.excel.hdr()` for multi-row headers.
- For messy Excel columns mixing dates, text, and numbers, pass `col_types = "text"` to `carobiner::read.excel()` / `read.excel.hdr()` and parse explicitly — never hide read warnings with `suppressWarnings()`.
- Build output in `d` (`d1`, `d2`, ...); do not pull values from another `r` by positional index inside `d` — build a separate `d` and merge on a key. Map direct `r$... -> d$...` conversions inside `data.frame(...)` (one line per variable); reserve later `d$... <-` lines for table-wide constants, housekeeping, multi-column derivations, or cleanup.
- Avoid using other R packages than carobiner. Always use `pkg::fun()`, never `library()`/`require()`. Indent with **tabs** and keep Unix (LF) line endings. Translate non-English text in `d` to English. One operation per line where reasonable. Keep scripts simple: do not read unused files in the final script. Only create helper functions for a significant reduction in script length.
- **Write for the actual dataset, not hypothetical variants**: you know whether `long` exists and which columns are populated. Never add defensive `if (is.null(long) || nrow(long) == 0)` branches around `write_files()` or `if (all(is.na(...)))` cleanup loops.
- **Integrity checks**: verify key match and row counts after merges, check `setdiff()` after lookups/recodes, and check `anyDuplicated()` on `plot_id` and `long` keys.

### Variables, treatments, and values
- **Process all interpretable, non-redundant variables.** List possibly relevant unprocessed columns/sheets/files in `## NOT PROCESSED` (source, name, meaning, reason — skip purely administrative or already-used columns).
- **Never add empty placeholder columns** (`NA` or `""`) just to silence `missing variables`. Omit genuinely unavailable required variables and note them in `## MISSING`.
- **Keep management-history rows** (e.g. compost/cover-crop plots with `NA` yield in year 1); drop only rows with no measurements and no management history.
- **Explicit treatment variables**: every treatment factor must be its own interpretable column (never buried only in `treatment`), even when terminag lacks a term (propose a clear new variable name).
- **New variables & unmatched values**: propose clear names (no unit in the name, no time/stage/depth baked into wide names) and list them with meaning + unit in `## NEW VARIABLES`. Keep unstandardized diseases, pests, or other controlled-vocabulary terms in the proper Carob column (`disease`, `pest_species`, etc. — in `long` if multiple) rather than splitting them into ad-hoc `*_` wide columns, and list missing terms in `## NEW VARIABLES`. In `pest_species`, genus-level taxa use the bare genus name without `"spp."` (e.g. `"Meloidogyne"`).
- **Missing-value sentinels**: beyond text `na.strings` (`"."`, `"- - -"`), inspect numeric columns for sentinel missing codes (`0` in coordinates/elevation/heights/phenology days, or `0`/`-9` on 1–5 / 1–9 rating scales). Recode verified sentinels to `NA` with a `#` comment, while keeping genuine `0` yields (e.g. severe stress/crop failure).
- **Types & strings**: coerce explicitly (`as.numeric()`, `as.integer()`); `trimws()` stray whitespace; `carobiner::fix_name(x, "title")` for admin/location names; controlled values lowercase (`tolower()`). `intercrops` uses `";"` (`"common bean;cowpea"`); `crop_rotation` separates sequential steps with `";"`, combines intercropped species within one rotation step with `"_"` (`"maize_common bean;groundnut"`), and separates multiple rotations with `"#"`.
- **Housekeeping**: `trial_id` = one per location × season (or unique per row/household for surveys), `on_farm`, `is_survey`, geography, `yield_part`.
- **Intercrops, mixtures, and sequential crops**:
  - **Harvested separately**: `crop` is a single accepted crop name (put companion species in `intercrops`, `";"`-separated). Split intercrop plots into one row per component crop whenever yields are harvested separately or crop-specific measurements (`seed_rate`, `planting_date`, `herbicide_times`, etc., even if unharvested) exist per crop — sharing `plot_id`, swapping `crop`/`intercrops`, setting `yield = NA` if unharvested, with distinct `record_id` for `long`. Let the treatment name decide sole vs. intercrop (note contradictions in `## ISSUES`).
  - **Mixtures harvested together as one crop** (e.g. grass-clover, barley-pea): keep as a single row with all mixed species in `crop` (separated by `";"`, e.g. `"barley;pea"`, ignoring the `invalid terms` warning) and set `intercrop_type = "mixed"`.
  - **Multiple crops in sequence**: attach plot-level soil/management measurements only to the specific crop/season they belong to.
- **Striga**: code as weed (`weed_density`, `weed_species`, `weed_severity`, `striga_trial`, `striga_infected`), not `pest_*`.
- **Measured data only**: drop simulated/modeled outputs (note why). Comment whether measurements are instantaneous or averaged (and over what period).

### Long format (`long`) and weather (`wth`)
- **Repeated observations** (over time, growth stages, soil profile depths, split applications, or timed irrigation events): keep every observation in `long` via `carobiner::write_files(path, meta, d, long=dlong)`. Never pick only the last value or topsoil layer, drop time info, aggregate away repeated readings, or force incompatible record types into one wide row. Put soil profile layers in `long` with `depth_top`/`depth_bottom`, and timed irrigation events in `long` with `date`, `irrigation_start_time`, and `irrigation_end_time` (`"hh:mm"`).
- **Compound quantity + moment/stage/depth columns belong in `long`** — even for two moments (e.g. flowering vs. maturity, initial vs. final) or a single in-season DAP (never `stem_dw_anthesis_`, `root_weight_30_das_`, `rld_0_15_`). Store the base variable (`dw_stems`, `plant_height`, ...) with standard terminag keys (`growth_stage`, `DAP`, `DAE`, `date`, `timing`, `depth_top`/`depth_bottom`, `order`/`rep` — not custom `stage_`/`DAS_`/`sampling_moment_`) plus a link key to `d` (`record_id`, `plot_id`, `trial_id`, or `hhid`). Drop rows in `dlong` where all measured values are `NA`. Partly-wide `long` tables (one row per record × time/depth) are preferred over pure `variable`/`value`.
- **Weather (`write_files(..., wth=weather)`)**: never aggregate weather into `d`. Aggregate sub-hourly weather (1–30 min) to hourly (`HH:00`) using `carobiner::get_function("aggregate_hourly", path, "weather")` (`scripts/weather/_functions.R`: sum accumulated vars, min/max extremes, circular mean `wdir` + `wind_dir_max` at peak `wspdmx`, mean state/flux vars).

---

## 6. Units & conversions

- **Yield**: `kg/ha` fresh weight of `yield_part` (`t/ha * 1000`); compute `production / area` when both are given. Set `yield_moisture` (%; check whether the reported yield is adjusted to a standard moisture or is as harvested, and use the moisture of the reported yield). **Do not provide `yield_isfresh` if `yield_moisture` is provided.** Only use `yield_isfresh` when `yield_moisture` is unknown (`NA`): `TRUE` if yield is known to be fresh weight (any moisture > 0%), `FALSE` only if 0% moisture (dry matter), or `NA` if unknown (when `yield_moisture` is all `NA`, `carobiner` checks require `yield_isfresh`). When yield is already adjusted to a standard moisture (e.g. 12.5% or 15% in maize), drop the raw harvest grain-moisture column into `## NOT PROCESSED` (do not map it to `yield_moisture`, `storage_moisture`, or a new `grain_moisture` variable). If both gross and marketable yield are reported, `yield` is the gross yield and `yield_marketable` the marketable yield; check which is available for each treatment.
- **Dry-matter yields**: never attach fresh `100 - DM%` to dry-matter yield (set `yield_moisture = 0` and omit `yield_isfresh`; use `dmy_total`/`dmy_residue`/`yield_dry`, or `y_total`/`y_residue` if fresh/dry is unstated).
- **Equivalent yields (REY, MEY)**: never put price-scaled equivalent yields in `yield` for non-reference crops; use a dedicated column (e.g. `rice_equivalent_yield_`).
- **Area**: ha (`1 acre = 0.4046863 ha`).
- **Fertilizer**: elemental N, P, K, S, lime in `kg/ha` (`P = P2O5 / 2.29`, `K = K2O / 1.2051`; product fractions in terminag `values_fertilizer_type.csv`). **A control / "no fertilizer" / "none" level is `0`, never `NA`.** An unmentioned nutrient is `0` only when the full fertilizer regime is described. If both product rate and nutrient rate are given, infer the hydrate/form consistently; if rates contradict each other, leave `NA` and quote both in `## ISSUES`. Keep math simple (`rate * fraction`; sum split applications or put in `long` — never multiply a fraction by a grand total).
- **Tissue nutrient concentration vs uptake**: terminag `grain_N`, `residue_N`, `leaf_N`, `grain_Zn`, … are **concentrations** (usually `mg/g`). Do **not** invent `grain_N_uptake_` / `residue_N_uptake_` / `grain_Zn_uptake_` for kg/ha (or g/ha) uptake. Convert uptake to concentration when mass is available (`grain_N = uptake_kg_ha / yield_kg_ha * 1000`; for Zn in g/ha, `grain_Zn = uptake_g_ha / yield_kg_ha`). Prefer a reported concentration when both concentration and uptake are given. Aboveground **uptake** (kg/ha) maps to `crop_N` / `crop_P` / `crop_K` (and grain + residue uptake may be summed into `crop_N`). Comment the conversion; if uptake and yield/biomass conflict, keep the reported concentration (or leave `NA`) and note in `## ISSUES`.
- **Dates & timing**: ISO strings `"YYYY"`, `"YYYY-MM"`, or `"YYYY-MM-DD"` (construct `"YYYY"`/`"YYYY-MM"` rather than leaving `NA` and inventing `*_month_`, unless year is unknown). Handle Excel serials (`as.Date(x, origin="1899-12-30")`) or `carobiner::parse_dates()`; comment ambiguous dates. Sanity-check date order and crop duration (`planting_date` → `emergence_date` → flowering/anthesis → `harvest_date`) for DD/MM vs. MM/DD swaps and 1–2 year typos; fix verifiable swaps/typos with a `#` comment and `## ISSUES` note, or set biologically impossible dates to `NA`. For relative timings, use `*_dap` (e.g. `fertilizer_dap`) if `planting_date` is not available; otherwise compute the date. Distinguish `emergence_date`/`DAE` from `planting_date`/`DAP`.
- **Prices**: include `currency` whenever `crop_price` is present.
- **No per-plot / per-plant weights**: normalize weights/counts to per-ha using plot area or `plant_density` and keep `*_density` so per-plant values remain recoverable. If area/density is absent, drop `g/plant` / `mg/plant` weights and raw per-plot counts (e.g. harvested plants/ears or Striga counts per plot) and list in `## NOT PROCESSED` (keep only explicit terminag per-plant vars like `nodule_plant`, `seed_weight`).
- Comment non-obvious conversions/assumptions and include URLs for external sources.

---

## 7. Georeferencing

Every distinct site needs `longitude`/`latitude` (guide: <https://carob-data.org/contribute/georeference.html>).

- **Source coordinates**: if the data or publication give coordinates, use them with `geo_from_source = TRUE`. Never overwrite known coordinates without a documented reason. Distinguish the trial location (`country`/`location`/`longitude`/`latitude`) from germplasm/accession collection origin (`variety_origin`).
- **Never use point coordinates from Dataverse metadata** (e.g. JSON bounding-box or coverage fields) in `d`. For single-location datasets you may report them in `## NOTES`; for multi-location datasets do not note them.
- **Missing coordinates**: do not leave `country`, `adm1`, or coords blank when the title, filename, or station name identifies them. Search web/Google Maps/GeoNames/papers for villages and stations (since `geocode()`/OSM misses small villages), verify points fall inside their GADM unit, and fall back to `adm_pointRadius()` only for unfound names (listing unfound names in `## ISSUES`). Impute approximate coords with `geo_from_source = FALSE`, `geo_uncertainty`, `geo_source`, and a `#` comment documenting the basis.
- **Admin vs. place names**: `adm1`–`adm4` (title-cased) are **official GADM administrative units only** (reconcile spellings to GADM, matching with higher levels to avoid duplicate lower names). Villages, farms, stations, and markets go in `location` (before `site` — `site` is not allowed without `location`). If `location`/`site` lacks coordinates, note that the author should georeference via Google Maps.
- **Coordinate checks & DMS**: if coords fall outside the country, check swapped lat/lon or missing minus signs. Also check that reported station coordinates actually match the named site (watch for invalid DMS minutes >59, 1-digit typos landing hundreds of km away inside the same country, or copy-pasted coordinates from another site). Parse DMS with `carobiner::dms_to_dd()` using axis-appropriate `default_hem` (never one default for both axes) and verify the resulting bounding box against the country.
- **No live lookups in `carob_script()`**: never call `geo_adm()`, `adm_pointRadius()`, `geocode()`, `geodata::gadm()`, etc. inside the script — derive offline, then hard-code a small lookup `data.frame` (`carobiner::dfput()` helps) and `merge` into `d`.

---

## 8. Associated publication

First check `ff` for bundled PDFs. Otherwise locate the linked/matching paper and read **Methods** (and study-area/supplementary sections) for constants and context missing from the tables: coordinates/sites, dates, fertilizer, irrigation, spacing, `on_farm`, design, units, `yield_part`.

- Hard-code paper-only constants with a `#` comment citing Methods (apply only to the relevant subset).
- If paper and data disagree on measured values, keep the data and note the discrepancy in `## ISSUES`.
- If paywalled or absent, omit unavailable variables and note in `## ISSUES`.

---

## 9. Testing, warnings, header comments, and post-test touch

Test in a clean R session:
```r
devtools::load_all("<root>/carobiner")
carob_script <- NULL; source("scripts/<group>/<dataset_id>.R")
carob_script(path = "<root>/carob/carob")
```

### Resolving `write_files()` messages & R warnings
- **`missing variables`**: add a real value if available; otherwise omit and list in `## MISSING` (never add empty `NA` columns).
- **`unknown variables`**: map to terminag, or keep meaningful new variables with `_` names and document in `## NEW VARIABLES`.
- **`out of bounds`**: fix unit/calculation errors; **never set real outliers to `NA`** — keep them and, when many values are out of bounds, check *why* (few plots, median outside terminag limit, or treatment-driven) and state it in one short `## ISSUES` line.
- **`bad datatype` / `empty` / `untrimmed`**: coerce explicitly; clean with `trimws()`.
- **`NA detected`**: investigate/fix; never drop rows merely to silence it.
- **`invalid terms`**: fix spelling/case variants; keep meaningful missing vocab values and list in `## NEW VARIABLES` (do not replace with `"none"`/`"unknown"`). Join multiple values with `"; "` even if `multiple_allowed = "no"`. Use `"unknown"`, `"none"`, `"mixture"` only literally.
- **No R warnings (especially `NAs introduced by coercion`)**: fix missing-value markers via `na.strings`/`na` at read time, or repair dirty strings (month names, embedded units, mixed units) before coercing. Never use `suppressWarnings()`, `suppressMessages()`, `options(warn=-1)`, `try()` swallowing, or numeric-only regex filters (`grepl("^[0-9.]+$", x)`) to hide warnings. Every remaining warning must be unavoidable and explained in `#` / `## ISSUES`.

### Final self-check & post-test touch (`build_carob.bat`)
Before handing off, check: no assumed `irrigated`/`on_farm`/`season` ("implied" is not "stated"); paper-only values restricted to the exact rows reported; `treatment_vars`, `response_vars`, and `## NEW VARIABLES` match the exact column names in `d`.

`build_carob.bat` runs `carobiner::make_carob(..., cache=TRUE)`, skipping scripts whose `data/clean/` output is newer than the `.R` file. After the **final** test run of any modified script in `scripts/<group>/`, touch it so its `mtime` is newer than the test output (exempt: `_todo/`, `_draft/`, `_pending/`, `_rejected/`, `_AI/`):
```powershell
(Get-Item <path-to-script.R>).LastWriteTime = Get-Date   # Windows PowerShell (or `touch` on Unix)
```

### Header comment blocks
Keep each `## ISSUES` / `## NOTES` point to one concise line (put settled facts and evidence in code comments, not `## ISSUES`):
- **`## ISSUES`** *(most important)*: succinct items needing human action/judgment or worrisome data-quality issues. Omit settled facts, routine implementation notes, and raw `write_files()` output.
- **`## NEW VARIABLES`** *(most important)*: new variables (meaning + unit) and unmatched vocabulary values.
- **`## MISSING`**: required variables genuinely unavailable from data, codebook, or paper.
- **`## NOTES`** *(less critical)*: brief summary of non-obvious decisions/quirks; omit obvious code narration.
- **`## NOT PROCESSED`**: possibly relevant raw columns/sheets/files left out and why.
- Do not refer to `ISSUES` by number in code comments; put non-trivial comments on their own line above the code.

---

## 10. Folders, rejecting datasets, and PR conventions

- **Folders**: `scripts/_draft/<group>/` (WIP), `scripts/_AI/_rejected/` (auto-rejected queue), `scripts/<group>/<dataset_id>.R` (finished — compiled by `make_carob()`), `scripts/_rejected/<group>/`. Do **not** add new files to `_pending/` — use `_rejected/` instead. Move finished scripts out of `_draft/` (or `git mv` out of `_todo/`).
- **Rejecting datasets**: move to `scripts/_rejected/<group>/` (and add a clear `## REJECTED` reason in the script header) if data are unreadable, collected in a lab/greenhouse rather than field (greenhouse variety-trait experiments are OK), treatment variables or randomization keys are missing from data, surveys lack quantitative georeferences, or both location and planting date are missing. Explain why in the PR.
- **PRs & commits**: one dataset per PR on a branch named after the script; push review fixes to the same PR/branch. Commit message: `<new|edited> <group> script <uri>`. PR message: very succinct — 1 line per `## ISSUES`/`## NEW VARIABLES` item (or `_rejected` reason) plus remaining `write_files()` messages and why acceptable; no boilerplate.

---

## 11. Group-specific notes

- **`varieties`**: set `treatment = variety`, `variety_pedigree`, `variety_type` (check abstract), flag check varieties; densities = `10000 * as.numeric(count) / as.numeric(plot_area)`.
- **`survey`**: observational study with no treatments (includes field/weed/soil surveys, not just households); `data_type = "survey"`, `is_survey = TRUE`, unique `hhid`, crop/yield/management relaxed; merge multi-module tables.
- **`soil_samples`**: observational field soil survey (`data_type = "survey"`, `is_survey = TRUE`); focus on soil vars and `sample_id`, still set `on_farm` and geography; nutrients in ppm (`kg/ha / ~1.1`, comment assumption).
- **`pest_disease`**: set `stress` (e.g. `"pests;disease"`) and terminag incidence/severity/score variables.

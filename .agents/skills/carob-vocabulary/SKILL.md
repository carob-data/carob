---
name: carob-vocabulary
description: >-
  Look up accepted Carob variable names, required fields, and controlled
  categorical values in terminag and carobiner, and name new variables or
  unmatched terms consistently. Use when mapping raw columns to Carob names,
  checking controlled vocabularies, or formatting multi-value strings.
---

# Carob Vocabulary (`terminag` & `carobiner`)

Allowed variable names, types, bounds, and categorical values live in **terminag** (<https://github.com/controvoc/terminag>). Do **not** edit terminag from `carob`, and do **not** assume a git clone of terminag sits next to `carob`.

## Finding & Searching Cached Vocabulary Files

`carobiner` reads terminag via `vocal` (default `"github:controvoc/terminag"`, pointer in `<user_data_dir()>/.carob/voc`) into a per-user cache:

```text
<rappdirs::user_data_dir()>/.vocal/controvoc/terminag/
    variables/variables_<group>.csv   # names, types, valid_min/valid_max, vocab key
    values/values_<name>.csv          # accepted categorical values
    sha.txt                           # cached upstream commit
```

Platform cache roots:
- Windows: `C:/Users/<you>/AppData/Local/...`
- macOS: `~/Library/Application Support/...`
- Linux: `~/.local/share/...`

Prefer reading the cached CSVs directly. In R you can also use:
- `vocal::accepted_variables()`
- `vocal::accepted_values("crop")`
- `carobiner::carob_vocabulary()`

Required variables (and `NAok`) live in `carobiner`'s `terms/required_variables.csv`, which `write_files()` checks.

### Search Thoroughly Before Creating New Variables

- Search **both `name` and `description`** across all `variables_*.csv` with synonyms before creating a new variable or putting a column under `NOT PROCESSED` in `notes`.
- Pay special attention to commonly missed families and mappings:
  - Cost, labour, and fuel: `seed_cost`, `land_prep_cost`, `fertilizer_cost`, `herbicide_cost`, `irrigation_cost`, `irrigation_fuel`, `weeding_labour`, `biocide_cost`
  - Operations & traits: `*_trial`, `*_used`, `*_times`, `*_dap`, `*_date`, `*_type`, `*_method`, `*_implement`, `dmy_*` vs. `fwy_*`; green-manure/residue incorporation → `land_prep_date`; operation counts → `herbicide_times` / `weeding_times` / `biocide_times`; pair severity/score variables with `severity_scale`; rice tillers → `stem_density`, sunflower seed set → `grain_fill`
  - **Unspecified "pesticide"**: (common in farm surveys), map counts/costs/use to `biocide_times`, `biocide_cost`, `biocide_used` rather than assuming `insecticide_*`.
  - **Fertilizer amounts & types**: always use separate elemental columns (`N_fertilizer`, `P_fertilizer`, `K_fertilizer`, `S_fertilizer`, … in `kg/ha`) whenever product grades are known, with `fertilizer_type` (`";"`-separated) and total `fertilizer_amount`. **Never create separate product-weight columns** (e.g. `urea_amount`, `npk_amount`). When product grades are unknown so elemental rates cannot be computed, leave affected elemental columns `NA` and summarize known product classes in `fertilizer_type` (e.g. `"N;P;K"`, `"NPK"`) alongside total `fertilizer_amount`.
  - **Landscape, variety class, and season**: combine parcel type and topography into `landscape_position` (`";"`-separated); put crop/rice types (e.g. `japonica`, `indica`, `hybrid`) in `variety_type`; put cropping seasons (e.g. `early`, `middle`, `late`) in `season` (not `season_label`), accepting `invalid terms` and listing missing terms in `## NEW VALUES`.
  - Organ-specific variables: `grain_*`, `tuber_*`, `leaf_*`, `root_*`, `residue_*`
  - Method variants: `soil_pH_CaCl2`, `soil_pH_KCl`, etc.
- Use the standard terminag variable even when the unit is unstated (comment the assumed unit) or when a conversion is needed (e.g. harvest time in months after emergence → `harvest_date`).
- Skip redundant derived columns (e.g. residue DM% when both `dmy_residue` and `fwy_residue` are stored).
- **Soil analysis methods**: for a single dataset-wide method, pass `var_meta = data.frame(variable = "soil_P", method = "Olsen")` to `carobiner::write_files(..., var_meta = soilmeta)` (keep `var_meta` strictly dataset-level). For multiple methods within one dataset (either across records or multiple methods on the same sample), move the variable into `long` with `record_id` (or `plot_id`/`trial_id`) and the `method` column (from `variables_general.csv`); do not use `soil_P_method` / `soil_N_method` / `soil_Zn_method` (removed from terminag) or create new wide columns.

## New Variables & Unmatched Controlled Values

- Propose clear new variable names:
  - **Plain descriptive names without a trailing `_`** (e.g. `production_status`, `fertilizer_times`)
  - No unit baked into the name
  - No time, growth stage, or depth baked into wide names (use `long` instead — see `carob-long-format`)
  - Never keep unstandardizable columns as new variables (values that do not make sense given the unit provided, or given any reasonable guess for the unit; a missing unit alone is not a reason to omit) — omit them and list under `NOT PROCESSED` in `notes`
  - Document every new variable with its meaning and unit, each on its own line in the top-of-file `## NEW VARIABLES` comment block (do not include `(checked ...)` notes).
- Keep unstandardized diseases, pests, or other controlled-vocabulary terms in the proper Carob column (`disease`, `pest_species`, `season`, `fertilizer_type`, etc. — in `long` if multiple) rather than splitting them into ad-hoc wide columns, and list the missing categorical values in `## NEW VALUES` (column name, value, and meaning — no `(checked ...)` notes).
- In `pest_species`, genus-level taxa use the bare genus name without `"spp."` (e.g. `"Meloidogyne"`).
- Do not replace meaningful unmatched values with `"none"` or `"unknown"`; use `"unknown"`, `"none"`, and `"mixture"` only literally.

## String & Delimiter Conventions

- Coerce types explicitly (`as.numeric()`, `as.integer()`).
- Clean stray whitespace with `trimws()`.
- Title-case administrative/location names with `carobiner::fix_name(x, "title")`.
- Lowercase controlled categorical values (`tolower()`).
- Translate non-English text in `d` to English.
- Multi-value delimiters (always `";"` without a space, never `"; "`):
  - `intercrops`: `";"` (e.g. `"common bean;cowpea"`).
  - `crop_rotation`: `";"` separates sequential steps, `"_"` combines intercropped species within one step, `"#"` separates multiple rotations (e.g. `"maize_common bean;groundnut"`).
  - Multiple values in other controlled fields: join with `";"` even if `multiple_allowed = "no"` in terminag.

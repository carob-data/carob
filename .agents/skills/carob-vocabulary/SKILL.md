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

- Search **both `name` and `description`** across all `variables_*.csv` with synonyms before creating a new variable or putting a column in `## NOT PROCESSED`.
- Pay special attention to easy-to-miss variable families:
  - `*_trial`, `*_used`, `*_times`, `*_dap`, `*_cost`, `*_labour`
  - Organ-specific variables: `grain_*`, `tuber_*`, `leaf_*`, `root_*`, `residue_*`
  - Method variants: `soil_pH_CaCl2`, `soil_pH_KCl`, etc.

## New Variables & Unmatched Controlled Values

- Propose clear new variable names:
  - No unit baked into the name
  - No time, growth stage, or depth baked into wide names (use `long` instead — see `carob-long-format`)
  - Document every new variable with its meaning and unit in `## NEW VARIABLES`.
- Keep unstandardized diseases, pests, or other controlled-vocabulary terms in the proper Carob column (`disease`, `pest_species`, etc. — in `long` if multiple) rather than splitting them into ad-hoc `*_` wide columns, and list the missing terms in `## NEW VARIABLES`.
- In `pest_species`, genus-level taxa use the bare genus name without `"spp."` (e.g. `"Meloidogyne"`).
- Do not replace meaningful unmatched values with `"none"` or `"unknown"`; use `"unknown"`, `"none"`, and `"mixture"` only literally.

## String & Delimiter Conventions

- Coerce types explicitly (`as.numeric()`, `as.integer()`).
- Clean stray whitespace with `trimws()`.
- Title-case administrative/location names with `carobiner::fix_name(x, "title")`.
- Lowercase controlled categorical values (`tolower()`).
- Translate non-English text in `d` to English.
- Multi-value delimiters:
  - `intercrops`: `";"` (e.g. `"common bean;cowpea"`).
  - `crop_rotation`: `";"` separates sequential steps, `"_"` combines intercropped species within one step, `"#"` separates multiple rotations (e.g. `"maize_common bean;groundnut"`).
  - Multiple values in other controlled fields: join with `"; "` even if `multiple_allowed = "no"` in terminag.

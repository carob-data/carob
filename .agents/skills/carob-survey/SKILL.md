---
name: carob-survey
description: >-
  Process household, farm, field, and socio-economic survey datasets into Carob
  format. Use when writing or improving a `scripts/survey/` script, merging
  multi-module survey tables, decoding ODK/CSPro questionnaires, or handling
  household and parcel records.
---

# Carob Survey Scripts (`scripts/survey/`)

Surveys are observational studies with no experimental treatments — including household, field, weed, and soil surveys.

## Core Metadata & Housekeeping

- Set `data_type = "survey"`, `is_survey = TRUE`, and `treatment_vars = "none"`.
- Crop, yield, and management requirements are relaxed relative to experiments.
- **`hhid`**: if the survey has households, assign a unique `hhid` per household. Not all surveys do (e.g. field, weed, or soil surveys); never invent households. A `missing variables` message about `hhid` is then expected.
- **`trial_id`** depends on the survey: choose the unit that fits how the data were collected (e.g. household, field or site, location × season, or row), and explain the choice in a `#` comment. `carobiner` does not require it for surveys.
- **Verify `hhid` uniqueness** with `anyDuplicated(hhid)` even when a column is documented as a unique ID (raw survey exports occasionally assign the same ID to two distinct households; disambiguate with `make.unique()` and document in `notes`).

## Merging Multi-Module & Parcel + Household Tables

- Read each used module into its own `r` and build clean per-module `d` tables, then join with plain base `merge()` on keys (`hhid`, `field_id`, `season`, `crop`).
- **Never stack parcel/plot tables and household × season tables with a synthetic `record_type` column** when they refer to the same households (that duplicates households). Instead:
  - Merge parcel/plot rows with household × season rows on `(hhid, season, crop)` (multiple plots per household are expected and fine).
  - Use `all = TRUE` if some household-only rows have no matching parcel record (leaving `field_id = NA` on those rows).
  - Keep parcel-level `field_size`, `yield`, `variety`, and `variety_type` where present, falling back to household values when missing; attach household-level per-ha rates, costs, labour, prices, and constraints to matching crop parcels.
- When multiple livestock species counts are surveyed per household, store herd counts in `long` (`hhid`, `animal`, `heads`) and/or `TLU` in `d`.
- If a **separate dataset** has records for the same households or fields (e.g. soil samples), name it in `related_to` (see `AGENTS.md`, Section 2) and keep the linking key in `d`. If it has the **same records** (e.g. panel rounds that were released twice), see `carob-duplicates`.

## Questionnaires, ODK Workbooks & Common Survey Quirks

- **Inspect ODK / CSPro / questionnaire workbooks** (`survey`, `choices`, `external_choices`, and `hint` columns) before assuming numeric admin, crop, or unit codes are unlabelled.
- **Completed vs. expected harvests**: check whether a survey distinguishes finished harvest (`yield`) from uncompleted/expected harvest estimates (`expected_yield` — often revealed by a "finished harvesting?" flag or ODK `hint`).
- **`"Other (specify)"` placeholders**: substitute companion free-text columns (`*_other`, `*o`, `*_alt`) before populating `location`, `variety`, or multi-select fields, and strip literal `"Other (specify)"` tokens.
- **Very small areas** (a general consideration, not a hard rule): if a reported plot or crop area is very small, keep the area, but consider setting `yield` and other per-hectare values (e.g. fertilizer or seed rates) to `NA`, because they can become impossibly high. There is no fixed limit; look at how the values change with area in the data. For example, yields were impossible only below 0.001 ha in one survey (garden plots just above that were plausible), but in another the plots of 0.01 ha or less had a median yield of 178,000 kg/ha. Explain the limit you use in a `#` comment and in `notes`.
- **Unstandardizable columns**: if a survey column lacks units in the codebook (e.g. seed quantity or plot area with unstated unit), keep it using the most reasonable unit given the values, and comment the assumed unit (add a line to `issues` if it remains uncertain). Only if the values do not make sense given the unit provided, or given any reasonable guess for the unit, omit it from `d` and list it under `NOT PROCESSED` in `notes` — never keep it under `## NEW VARIABLES`.

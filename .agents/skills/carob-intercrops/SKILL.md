---
name: carob-intercrops
description: >-
  Apply Carob conventions for intercrops, mixed crops, and sequential
  rotations. Use when handling intercropped plots, crop mixtures, or sequential
  crop rotations in a Carob script.
---

# Carob Intercrops, Mixtures & Rotations

## Intercrops Harvested Separately

- Put a single accepted crop name in `crop`, and list companion species in `intercrops` (`";"`-separated, e.g. `"common bean;cowpea"`).
- **Split intercrop plots into one row per component crop** whenever yields are harvested separately OR crop-specific measurements exist per crop (`seed_rate`, `planting_date`, `herbicide_times`, etc. — even if one component is unharvested):
  - Share the same `plot_id` across component rows
  - Swap `crop` and `intercrops` between rows
  - Set `yield = NA` for an unharvested component
  - Assign distinct `record_id` values when linking to `long`
- Let the **treatment name** decide sole crop vs. intercrop; note any contradictions in the raw data under `issues`.

## Mixtures Harvested Together as One Crop

- For true mixtures that are harvested and used as one product (e.g. grass-clover, or barley-pea grown for forage or green manure), keep a **single row** with all mixed species in `crop` separated by `";"` (e.g. `"barley;pea"`), report the combined `yield`, and set `intercrop_type = "mixed"`.
- **Do not report a combined yield for crops with separate products** (e.g. maize and common bean): it has very little value. If only their combined harvest is available, keep one row per crop (see above), set `yield = NA`, and list the combined harvest under `NOT PROCESSED` in `notes`.

## Multiple Crops in Sequence

- Attach plot-level soil or management measurements only to the specific crop/season they belong to.
- Format `crop_rotation` with `";"` between sequential steps, `"_"` for intercropped species within one step, and `"#"` between multiple rotations (e.g. `"maize_common bean;groundnut"`).

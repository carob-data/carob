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
- Let the **treatment name** decide sole crop vs. intercrop; note any contradictions in the raw data under `## ISSUES`.

## Mixtures Harvested Together as One Crop

- For mixtures harvested together (e.g. grass-clover, barley-pea), keep a **single row** with all mixed species in `crop` separated by `";"` (e.g. `"barley;pea"` — accept the `invalid terms` message from `write_files()`), and set `intercrop_type = "mixed"`.

## Multiple Crops in Sequence

- Attach plot-level soil or management measurements only to the specific crop/season they belong to.
- Format `crop_rotation` with `";"` between sequential steps, `"_"` for intercropped species within one step, and `"#"` between multiple rotations (e.g. `"maize_common bean;groundnut"`).

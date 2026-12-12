---
name: carob-long-format
description: >-
  Structure repeated observations, multi-stage or multi-DAP measurements, soil
  profile layers, split applications, and timed irrigation events into Carob's
  auxiliary `long` table. Use whenever a dataset has repeated readings over
  time, growth stage, depth, or multiple events/pests per plot.
---

# Carob Long Format (`long`)

Pass repeated observations to `carobiner::write_files(path, meta, d, long=dlong)`.

## When to Use `long`

Keep every observation in `long` when data contain:
- Repeated measurements over time or growth stages (even just two moments, e.g. flowering vs. maturity, initial vs. final, or a single in-season DAP)
- Soil profile layers at multiple depths
- Split fertilizer or amendment applications
- Timed irrigation events
- Multiple pests, diseases, or weeds recorded separately per plot

Never:
- Pick only the last measurement or topsoil layer
- Drop timing/depth information or aggregate away repeated readings
- Force incompatible record types into one wide row
- Bake moment, stage, or depth into wide column names (never `stem_dw_anthesis_`, `root_weight_30_das_`, `rld_0_15_`)

## Keys & Layout

- **Link key to `d`**: include `record_id`, `plot_id`, `trial_id`, or `hhid` matching `d`.
  - When intercrop plots are split into one row per component crop in `d`, give each row a distinct `record_id` for linking `long`.
- **Standard terminag dimension keys**: use `growth_stage`, `DAP`, `DAE`, `date`, `timing`, `depth_top`, `depth_bottom`, `order`, or `rep` — never invent custom keys like `stage_`, `DAS_`, or `sampling_moment_`.
- **Base variable names**: store the standard base variable (`dw_stems`, `plant_height`, `soil_pH`, etc.) alongside its dimension key(s).
- **Partly-wide preferred**: prefer one row per `record × time/depth` with multiple measured columns over pure `variable`/`value` tall tables.

### Specific Record Types

- **Soil profile layers**: use `depth_top` and `depth_bottom` (cm).
- **Timed irrigation events**: use `date`, `irrigation_start_time`, and `irrigation_end_time` formatted as `"hh:mm"`.

## Cleanup & Integrity Checks

- Drop rows in `dlong` where all measured values are `NA`.
- Verify uniqueness on the `long` key columns with `anyDuplicated()`.
- Write for the actual dataset: you know whether `dlong` exists and is non-empty, so never wrap `write_files()` in defensive `if (is.null(long) || nrow(long) == 0)` branches.

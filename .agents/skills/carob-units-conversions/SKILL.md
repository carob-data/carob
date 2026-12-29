---
name: carob-units-conversions
description: >-
  Convert agricultural measurements, yields, fertilizers, tissue nutrients,
  dates, prices, and per-plot/per-plant observations into Carob standard units
  and handle numeric missing-value sentinels. Use when mapping numeric, date,
  yield, fertilizer, nutrient, or price columns in a Carob script.
---

# Carob Units, Conversions & Data Cleaning

Comment all non-obvious conversions and assumptions in code, and include URLs for external reference values.

## Yield & Moisture

- **`yield`**: `kg/ha` fresh weight of `yield_part` (`t/ha * 1000`); compute `production / area` when both are given. Use the observed yield reported by the authors — do **not** adjust it for plant stand. A yield that the source adjusted for missing plants goes in `yield_adj`, not in `yield`; see `carob-yield-stand`.
- **Fresh vs. dry weight**: only **oven-dried** weight is dry weight (`dmy_*`, `yield_dry`, 0% moisture). **Air-dried** (or sun-dried) weight still contains moisture and is **fresh weight** (`fwy_*`, `yield_isfresh = TRUE`). This applies to yield, residue, total biomass, and all other plant parts.
- **Missing yield**: check plant counts to distinguish crop failure (`0`) from unrecorded (`NA`).
- **`yield_moisture`** (%): check whether the reported yield is adjusted to a standard moisture or is as harvested, and record the moisture of the reported yield. Air-dried is not 0% moisture. For a **fresh** yield with a reported dry-matter %, compute `yield_moisture = 100 - DM%` (do not create a separate DM% variable).
- **Do not provide `yield_isfresh` if `yield_moisture` is provided.**
- Only use `yield_isfresh` when `yield_moisture` is unknown (`NA`):
  - `TRUE` if yield is known to be fresh weight (any moisture `> 0%`, including air-dried)
  - `FALSE` only if `0%` moisture (oven-dried dry matter)
  - `NA` if unknown (when `yield_moisture` is all `NA`, `carobiner` checks require `yield_isfresh`)
- When yield is already adjusted to a standard moisture (e.g. 12.5% or 15% in maize), drop the raw harvest grain-moisture column into `notes` (`NOT PROCESSED`) — do **not** map it to `yield_moisture`, `storage_moisture`, or a new `grain_moisture` variable.
- **Gross vs. marketable yield**: if both are reported, `yield` is gross yield and `yield_marketable` is marketable yield; check which is available for each treatment.
- **Dry-matter yields** (oven-dried): never attach fresh `100 - DM%` to a dry-matter yield. Set `yield_moisture = 0` and omit `yield_isfresh`. Use `dmy_total` / `dmy_residue` / `yield_dry` (or `y_total` / `y_residue` if fresh vs. dry is unstated).
- **Equivalent yields (REY, MEY)**: never put price-scaled equivalent yields in `yield` for non-reference crops; use a dedicated column (e.g. `rice_equivalent_yield`).

## Area & Per-Plot / Per-Plant Weights

- **Area**: `ha` (`1 acre = 0.4046863 ha`).
- **No per-plot / per-plant weights**: normalize weights and counts to per-ha using plot area or `plant_density`, and keep `*_density` so per-plant values remain recoverable. First check that the plot area is the area that was harvested (see `carob-yield-stand`).
- If area/density is absent, drop `g/plant` / `mg/plant` weights and raw per-plot counts (e.g. harvested plants/ears or Striga counts per plot) and list them under `NOT PROCESSED` in `notes`. Keep only explicit terminag per-plant variables (e.g. `nodule_plant`, `ears_plant`, `seed_weight`).

## Fertilizer

- Report elemental `N_fertilizer`, `P_fertilizer`, `K_fertilizer`, `S_fertilizer`, and `lime` in `kg/ha`:
  - `P = P2O5 / 2.29`
  - `K = K2O / 1.2051`
  - Product nutrient fractions live in terminag's `values/values_fertilizer_type.csv`.
  - Always use separate columns per elemental nutrient; **never** create separate product-weight columns (e.g. `urea_amount`, `dap_amount`) — put product names in `fertilizer_type` (`";"`-separated) and total product weight in `fertilizer_amount`. Where a product's grade is unknown (e.g. unspecified NPK), leave affected elemental nutrient columns `NA` (still computing exact elemental rates for plots that received only known products such as urea or no fertilizer).
- **A control / "no fertilizer" / "none" level is `0`, never `NA`.**
- An unmentioned nutrient is `0` only when the full fertilizer regime is described.
- If both product rate and nutrient rate are given, infer the hydrate/form consistently. If they contradict each other, leave `NA` and quote both in `issues`.
- Keep math simple (`rate * fraction`; sum split applications or place splits in `long` — never multiply a nutrient fraction by a grand total across products).

## Tissue Nutrient Concentration vs. Uptake

- Terminag `grain_N`, `residue_N`, `leaf_N`, `grain_Zn`, … are **concentrations** (usually `mg/g`).
- Do **not** invent `grain_N_uptake`, `residue_N_uptake`, or `grain_Zn_uptake` for `kg/ha` (or `g/ha`) uptake.
- Convert uptake to concentration when mass is available:
  - `grain_N = uptake_kg_ha / yield_kg_ha * 1000`
  - `grain_Zn = uptake_g_ha / yield_kg_ha` (when uptake is in `g/ha`)
- Prefer a reported concentration when both concentration and uptake are given.
- Aboveground **uptake** (`kg/ha`) maps to `crop_N` / `crop_P` / `crop_K` (grain + residue uptake may be summed into `crop_N`).
- Comment the conversion. If uptake and yield/biomass conflict, keep the reported concentration (or leave `NA`) and note in `issues`.

## Dates & Timing

- Use ISO strings: `"YYYY"`, `"YYYY-MM"`, or `"YYYY-MM-DD"`. Construct `"YYYY"` or `"YYYY-MM"` rather than leaving `NA` and inventing `*_month`, unless the year is unknown.
- Parse dates (including Excel serials and named-month strings) with `carobiner::parse_dates()` rather than writing custom date-parsing helpers or manual `as.Date(..., origin="1899-12-30")`; comment ambiguous dates.
- Sanity-check chronological order and crop duration (`planting_date` → `emergence_date` → flowering/anthesis → `harvest_date`) for DD/MM vs. MM/DD swaps and 1–2 year typos. Fix verifiable swaps/typos with a `#` comment and `notes` entry; record unresolved or biologically impossible dates (kept or set to `NA`) in `issues`.
- For relative timings, use `*_dap` (e.g. `fertilizer_dap`) when `planting_date` is unavailable; otherwise compute the calendar date.
- Distinguish `emergence_date` / `DAE` from `planting_date` / `DAP`; never call a derived emergence or ratooning date `planting_date`.
- Estimating `harvest_date = planting_date + maturity_days` is acceptable when `harvest_date` is unreported (add a `#` comment noting it is estimated).

## Other Units, Codebook Conflicts & Crop Protection

- If the codebook unit disagrees with the column name or data magnitude, decide from the actual values and document the unit used in a `#` comment.
- Note that `harvest_index` is in `%`.
- Capture pesticide/fungicide product, interval, number of applications, and application dates when reported.

## Prices

- Include `currency` whenever `crop_price` is present.

## Missing-Value Sentinels & Measured-Only Data

- Beyond text `na.strings` (`"."`, `"- - -"`), inspect numeric columns for sentinel missing codes:
  - `0` in coordinates, elevation, plant heights, or phenology days
  - `999` or `-99` in anonymized GPS coordinates/areas, fallow durations, or harvest quantities
  - `0` or `-9` on 1–5 or 1–9 rating scales
  - Corrupt GPS altitudes (e.g. `< 1` m in highland regions)
- Recode verified sentinels to `NA` with a `#` comment, while keeping genuine `0` yields (e.g. severe stress or crop failure).
- **Measured data only**: drop simulated/modeled outputs and note why. Comment whether measurements are instantaneous or averaged (and over what period).

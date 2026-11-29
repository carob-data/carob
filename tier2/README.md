# Carob Tier 2 Collections

Tier 1 scripts in `scripts/` follow a strict **one-DOI = one-script** rule: each script standardizes a single published dataset without enriching it from other DOIs.

**Tier 2** scripts in `tier2/` build curated, analysis-ready standalone collections by reading **only standardized Tier 1 outputs** (`data/clean/<group>/*.csv` and `*_meta.csv`), using the `related_to` metadata field (`role:dataset_id`, e.g. `soil:doi_10.7910_DVN_C6DIIC`) to discover linked datasets and applying explicit, reproducible cross-dataset joins.

## Design principles
1. **Tier 1 inputs only**: Tier 2 scripts never read raw files (`data/raw/`); they consume standardized Tier 1 CSVs and metadata from `data/clean/`.
2. **Metadata-driven discovery**: Member datasets are identified via `related_to` (`role:dataset_id`, such as `soil:`, `weather:`, `agronomy:`, `season:`, `overlaps:`) in Tier 1 `*_meta.csv`.
3. **Explicit provenance**: Every row retains its Tier 1 `dataset_id` (and companion `soil_dataset_id` when enriched with soil samples) so every value traces back to its original publication and license.
4. **Transparent join rules**: Non-trivial cross-release key normalizations (e.g. `Sidi2010a` -> `Sidi10LR`) live in the Tier 2 script rather than hidden in Tier 1 scripts.

## Collections
- [afsis_diagnostic_trials.R](afsis_diagnostic_trials.R) ([dataset inventory](afsis_diagnostic_trials.md)): Combines all 10 Tier 1 AfSIS Phase 1 nutrient-omission trial datasets (14 site-seasons across 11 sentinel sites in 5 countries) with lab wet-chemistry topsoil (wide) and subsoil (long) from `soil_samples/doi_10.7910_DVN_C6DIIC`.

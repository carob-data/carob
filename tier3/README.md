# Carob Tier 3 Collections

Tier 1 scripts in `scripts/` follow a strict **one-DOI = one-script** rule: each script standardizes a single published dataset without enriching it from other DOIs.

**Tier 2** is the compilation of the Tier 1 datasets by group (`data/compiled`), made with `carobiner::compile_carob`.

**Tier 3** scripts in `tier3/` build curated, analysis-ready standalone collections by reading **only Tier 2 data** (`data/compiled/`), using the `related_to` metadata field (`role:dataset_id`, e.g. `soil:doi_10.7910_DVN_C6DIIC`) to discover linked datasets and applying explicit, reproducible cross-dataset joins.

## Design principles
1. **Tier 2 inputs only**: Tier 3 scripts never read raw files (`data/raw/`) or Tier 1 files (`data/clean/`). They select datasets from the compiled data with `carobiner::get_tier2`. Duplicates between datasets have been removed from these.
2. **Metadata-driven discovery**: Member datasets are identified via `related_to` (`role:dataset_id`, such as `soil:`, `weather:`, `agronomy:`, `season:`, `overlaps:`) in the metadata (see `carobiner::get_related`).
3. **Explicit provenance**: Every row retains its Tier 1 `dataset_id` (and companion `soil_dataset_id` when enriched with soil samples) so every value traces back to its original publication and license.
4. **Transparent join rules**: Non-trivial cross-release key normalizations (e.g. `Sidi2010a021` -> `Sidi10LR021`) are in a table, `links/<collection>.csv`, with the dataset and the id on both sides, rather than hidden in Tier 1 scripts.
5. **Merging adds data, not records**: `carobiner::enrich` never changes the number of records or the reported values. It only fills missing values, and it stops if several rows match and there is no rule to summarize them. Data that do not fit on one row (such as several soil depths) go to a long table with `carobiner::enrich_long`.
6. **Records keep their identity**: `dataset_id` and `record_id` together identify a record, as in Tier 1 and Tier 2.

## Collections
- [afsis_diagnostic_trials.R](afsis_diagnostic_trials.R) ([dataset inventory](afsis_diagnostic_trials.md)): Combines all 10 Tier 1 AfSIS Phase 1 nutrient-omission trial datasets (14 site-seasons across 11 sentinel sites in 5 countries) with lab wet-chemistry topsoil (wide) and subsoil (long) from `soil_samples/doi_10.7910_DVN_C6DIIC`.

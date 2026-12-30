---
name: carob-duplicates
description: >-
  Handle records that are in more than one Carob dataset: when to keep and mark
  them (`duplicate_of`, `duplicate_in`, `duplicate_keep`), when to move a
  script to `_duplicates`, and what `carobiner::compile_carob()` does with the marks. Use when a
  dataset has some or all of the records of another dataset, when reviewing a
  compilation of other studies, or when `compile_carob()` reports duplicates.
---

# Duplicates Between Datasets

This is about the same records in **different datasets**, not about copies within a dataset.

**Do not remove records because they are also in another dataset.** A script standardizes its dataset as-is (tier 1). Mark the duplicates; they are dropped when the datasets are compiled (tier 2). Only move a script to `scripts/_duplicates/` if practically 100% of the records are in other datasets (see "Moving a script to `_duplicates`").

## Marking

Mark the records in **both** scripts. Leave the variables `NA` for all other records.

| Variable | Use in | Value |
|---|---|---|
| `duplicate_of` | the copy to drop | `dataset_id` of the dataset with the preferred copy |
| `duplicate_in` | the preferred copy | `dataset_id` of the dataset with the other copy |
| `duplicate_keep` | a copy (with `duplicate_of`) that must stay in the compilation | `TRUE` |

- Separate several `dataset_id`s with `";"`.
- **Preferred copy**: the one with plot data (rather than means) and the most variables. Values that are only in the other copy are lost in the compilation; mention important ones in `notes`.
- **`duplicate_keep`**: experiments must stay complete. Use it if an experiment would lack treatments without the copy, such as a control that several trials share. Do not use it if the whole experiment is in the other dataset.
- **Explain** in a `#` comment above the code how the duplicates were found (e.g. by treatment, replicate and yield), and add a line to `notes` with the number of records and the other dataset.
- Add `overlaps:<dataset_id>` to `related_to` in both scripts (see `AGENTS.md`, Section 2).

```r
	# found by treatment, replicate and yield; the 6 control plots are in both datasets
	d$duplicate_of <- ifelse(d$treatment == "Control", "doi_10.21421_D2_VR7CIY", NA)
	# keep these records when compiling, because the experiment has no other control plots
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)
```

## Is it really the same trial?

- Compare site, year, crop, variety, treatments, replicates, and several measured variables. A few equal yields can be a coincidence.
- If the values of the copies differ, find out why (e.g. moisture content, rounding, means of plots, adjustment for missing plants (see `carob-yield-stand`), data errors) and whether it is the same trial. Do not change the values to make them agree. If it is the same trial, mark the records and describe the difference in the `issues` of **both** datasets.
- **Means of plots that are in another dataset** are duplicates too: mark the means with `duplicate_of` and the plots with `duplicate_in`. If a dataset that compiles other studies has means that also include other plots, **ask the user** whether to mark them or to leave them out.

## Compiling

`carobiner::compile_carob()` drops a record with `duplicate_of` only if that dataset has a finished script (not in `_todo/`, `_rejected/`, `_duplicates/`, etc.) and records in `data/clean/`, in any group. Records with `duplicate_keep = TRUE` stay, with their mark. Review its messages (see `?carobiner::compile_carob` for the details):

- **not in sync**: only one of the datasets is marked, or the number of marked records or their yields differ. Fix the marks, unless the difference is explained in the scripts (e.g. means and plots).
- **full duplicates**: all records of a dataset were dropped, so its script can be moved to `_duplicates/`. Nothing is moved automatically; ask the user.

## Moving a script to `_duplicates`

If practically all records are in other datasets, propose to the user to move the script to `scripts/_duplicates/<group>/`, with the other dataset(s) under `## DUPLICATE` (see `carob-test-and-submit`). First check that no important data (also in `long`) are lost, and that the other datasets are finished; until then, mark the records.

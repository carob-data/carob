# AfSIS Phase 1 Diagnostic (Nutrient Omission) Trials — Dataset Inventory

Companion documentation for [afsis_diagnostic_trials.R](afsis_diagnostic_trials.R).

## Complete Site × Season Map (all 14 AfSIS Phase 1 diagnostic trial site-seasons)

| Site (Country) | Season | Crop | Tier 1 agronomy source | Tier 1 rows | Rows with topsoil wetchem (`C6DIIC`) | Notes |
|---|---|---|---:|---:|---:|---|
| **Kasungu** (Malawi) | S1 | Maize | `doi_10.25502_20180814_0923_HJ` | 325 | 317 (97.5%) | Primary IITA release (40 fields vs 32 in `C6DIIC`); joined on `FieldID` |
| **Kiberashi** (Tanzania) | S1 | Maize | `doi_10.25502_20180814_1135_HJ` | 168 | 160 (95.2%) | Primary IITA release; joined on `FieldID` |
| **Koloko** (Mali) | S1 | Sorghum | `doi_10.25502_20180814_1154_HJ` | 269 | 0 (0.0%) | Primary IITA release; `Field` renumbered in `C6DIIC` (cannot join by ID) |
| **Kontela** (Mali) | S1 | Sorghum | `doi_10.25502_20180814_1219_HJ` | 169 | 0 (0.0%) | Primary IITA release; `Field` renumbered in `C6DIIC` (cannot join by ID) |
| **Nkhata Bay** (Malawi) | S2 | Maize | `doi_10.25502_20180814_1355_HJ` | 290 | 290 (100%) | Primary IITA release (revived from `_rejected/`); joined on `FieldID` |
| **Pampaida** (Nigeria) | S1 | Maize | `doi_10.25502_20180814_1415_HJ` | 270 *(264 non-NA yield)* | 0 (0.0%) | Primary IITA release; `C6DIIC` wetchem has blank `FieldID`/`Cluster`/`Field` |
| **Sidindi** (Kenya) | S1 (LR2010) | Maize | `doi_10.25502_20180814_1446_HJ` | 214 | 214 (100%) | Primary IITA release; joined via [links/afsis_diagnostic_trials.csv](links/afsis_diagnostic_trials.csv) (`Sidi2010a` -> `Sidi10LR`) |
| **Thuchila** (Malawi) | S1 | Maize | `doi_10.25502_20180814_1514_HJ` | 288 | 258 (89.6%) | Primary IITA release (moved from `_pending/afsis/`); joined on `FieldID` |
| **Thuchila** (Malawi) | S2 | Maize | `doi_10.25502_20180814_1554_HJ` | 237 | 237 (100%) | Primary IITA release; joined on `FieldID` |
| **Finkolo** (Mali) | S1 | Maize | `doi_10.7910_DVN_C6DIIC` | *(part of 1,317)* | *(part of 1,168)* | Only published in `C6DIIC` (21 fields) |
| **Kandara** (Kenya) | S2 | Maize | `doi_10.7910_DVN_C6DIIC` | *(part of 1,317)* | *(part of 1,168)* | Only published in `C6DIIC` (27 fields; `Total_Nitrogen` corrupted -> `NA`) |
| **Nkhata Bay** (Malawi) | S1 | Maize | `doi_10.7910_DVN_C6DIIC` | *(part of 1,317)* | *(part of 1,168)* | Only published in `C6DIIC` (32 fields) |
| **Mbinga** (Tanzania) | S1 | Maize | `doi_10.7910_DVN_C6DIIC` | *(part of 1,317)* | *(part of 1,168)* | Primary IITA DOI (`1239_HJ`) currently in `_duplicates/` & unavailable (HTTP 503) |
| **Sidindi** (Kenya) | S2 (SR2010) | Maize | `doi_10.7910_DVN_C6DIIC` | *(part of 1,317)* | *(part of 1,168)* | Primary IITA DOI (`1504_HJ`) currently in `_rejected/` & unavailable (HTTP 503); 10 dup plots removed |
| **Thuchila** (Malawi) | S1 *(2 extra fields)* | Maize | `doi_10.7910_DVN_C6DIIC` | *(part of 1,317)* | *(part of 1,168)* | Fields `Thuc2009062` & `Thuc2009151` absent from `1514_HJ` |
| **Total Tier 3** | **14 site-seasons** | **Maize, Sorghum** | **10 Tier 1 datasets** | **3,547** *(349 trials)* | **2,644 (74.5%)** | Plus **30 matched subsoil profiles** (`20–50 cm`) in `afsis_diagnostic_trials_long.csv` |

---

## Companion & overlapping datasets

| Dataset ID | Group / Status | Role in Tier 1 / Tier 3 |
|---|---|---|
| `doi_10.7910_DVN_C6DIIC` | `scripts/soil_samples/` (Active) | All **635** AfSIS diagnostic-trial wet-chemistry soil samples (533 topsoil `0–20 cm`, 102 subsoil `20–50 cm`) across **12 sites** (the 11 yield sites above + **Ibi, Nigeria**). Linked to all 10 agronomy datasets via `related_to = "soil:doi_10.7910_DVN_C6DIIC"`. |
| `doi_10.7910_DVN_8AJQJJ` | `scripts/agronomy/` (Active) | Meta-analysis compilation; its 227 duplicate `DATA SOURCE == "AfSIS"` rows are filtered out in Tier 1 (`related_to = "overlaps:doi_10.7910_DVN_C6DIIC"`). |
| `doi_10.7910_DVN_UNLRGC` | `scripts/agronomy/` (Active) | AfSIS + FAO compilation; AfSIS rows are commented out in Tier 1 so only FAO trials are written (`related_to = "overlaps:doi_10.7910_DVN_C6DIIC"`). |
| `doi_10.25502_20180814_1239_HJ` | `scripts/_duplicates/agronomy/` | Primary IITA Mbinga DT2010 release; currently covered via `C6DIIC` while `data.iita.org` returns HTTP 503. |
| `doi_10.25502_20180814_1504_HJ` | `scripts/_rejected/agronomy/` | Primary IITA Sidindi SR2010 release; currently covered via `C6DIIC` while `data.iita.org` returns HTTP 503. |
| `doi_10.34725_DVN_66BFOB` | `scripts/soil_samples/` (Active) | AfSIS Phase 1 **LDSF sentinel-site survey** archived soils (2,002 samples); **0 SSN overlap** with `C6DIIC` diagnostic-trial soils. |

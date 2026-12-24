---
name: carob-georeferencing
description: >-
  Assign, verify, and format site coordinates and GADM administrative names for
  Carob datasets. Use when georeferencing trial locations, parsing DMS
  coordinates, reconciling adm1-adm4 with GADM, or building coordinate lookup
  tables in a Carob script.
---

# Carob Georeferencing

Every distinct site needs `longitude` and `latitude`. Reference guide: <https://carob-data.org/contribute/georeference.html>.

## Source Coordinates

- If the data or associated publication provide coordinates, use them and set `geo_from_source = TRUE`.
- Never overwrite known coordinates without a documented reason.
- Distinguish the **trial location** (`country`, `location`, `longitude`, `latitude`) from germplasm/accession collection origin (`variety_origin`).
- **Never use point coordinates from Dataverse metadata** (e.g. JSON bounding-box or coverage fields) in `d`.
  - For single-location datasets you may note them in `notes`.
  - For multi-location datasets do not note them.

## Missing Coordinates

- Do not leave `country`, `adm1`, or coordinates blank when the dataset title, filename, station name, ODK `external_choices`, or standard census district codes identify them.
- Watch for anonymized GPS coordinates masked with sentinels like `999` or `***CONFIDENTIAL***` — treat them as missing and georeference from the finest available admin/place name (`geo_from_source = FALSE`).
- Search the web, Google Maps, GeoNames, and papers for villages and stations (OSM/`geocode()` often misses small villages).
- Verify that every point falls inside its GADM administrative unit.
- Fall back to `adm_pointRadius()` only for names you cannot locate. Document assigned coordinates, centroid fallbacks, and replaced erroneous coordinates in `notes` (stating how many names were located vs. fell back to centroids); reserve `issues` for genuinely unresolved location problems (e.g. unlocated names left without coordinates or conflicting site identities).
- For imputed/approximate coordinates, set `geo_from_source = FALSE`, `geo_uncertainty`, `geo_source`, and add a `#` comment documenting the basis.
- **`geo_source` must name an identifiable source that someone can check**:
  - Good: `"GeoNames"`, `"GADM 4.1, adm2"`, the URL of the station's web page, or the DOI of a dataset or paper.
  - Not acceptable: generic labels such as `"gazetteer"` or `"research station gazetteer"`. Name a source only if you actually consulted it.
  - If coordinates come from the memory of an AI model, set `geo_source = "LLM memory"`. Prefer looking them up in a real source.
  - If `geo_from_source = TRUE`, set `geo_source` to `NA`, unless it is known how the location was obtained (e.g. `"GPS"`).
- **Sizing `geo_uncertainty`** (m): derive from actual site extent (e.g. `1000` m for a research station) or admin unit radius; derive from decimal precision if the source appears to be GPS readings.

## Administrative vs. Place Names

- `adm1`–`adm4` (title-cased via `carobiner::fix_name(x, "title")`) are **official GADM administrative units only**. Reconcile spellings to GADM and match with higher levels to avoid duplicate lower-level names.
- Villages, farms, research stations, and markets go in `location` (before `site` — `site` is not allowed without `location`).
- If a `location`/`site` lacks coordinates, note in `issues` that the author should georeference it via Google Maps.

## Coordinate Checks & DMS Parsing

- If coordinates fall outside the country, check for swapped latitude/longitude or missing minus signs. Also check GPS elevations for corrupt low readings (e.g. `< 1` m in highland areas).
- Verify that reported station coordinates match the named site. Watch for:
  - Invalid DMS minutes (`> 59`)
  - 1-digit typos landing hundreds of km away inside the same country
  - Copy-pasted coordinates from another site
- Always parse DMS coordinates with `carobiner::dms_to_dd()` (component form `dms_to_dd(d, m, s, hem=...)` or single-string form) rather than writing custom DMS helpers; use an axis-appropriate `default_hem` (never reuse one default hemisphere for both latitude and longitude), and check the resulting bounding box against the country.

## No Live Lookups in `carob_script()`

- Never call `geo_adm()`, `adm_pointRadius()`, `geocode()`, `geodata::gadm()`, or similar lookup functions inside `carob_script()`.
- Derive coordinates offline, then hard-code a small lookup `data.frame` (`carobiner::dfput()` helps) and `merge()` it into `d`.

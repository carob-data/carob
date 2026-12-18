# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Three Egyptian trials (42IDSN_109, 42IDSN_110, 42IDSN_113) have unusually high yields (12-30 t/ha); left as reported.

## NOTES
# International wheat nursery processed with proc_wheat (RawData, Loc_data, EnvData).
# Coordinates and country come from those files. geo_from_source is set inside proc_wheat.
# heading_days < 25 (e.g. 1-11 score in 42IDSN_3) and a single outlier yield (47916.5 kg/ha in 42IDSN_39) are set to NA.


carob_script <- function(path) {

"42nd International Durum Screening Nursery

International Durum Screening Nursery (IDSN) distributes diverse CIMMYT-bred spring durum wheat germplasm adapted to irrigated and variable moisture stressed environments. Disease resistance and high industrial pasta quality are essential traits possessed in this germplasm. It is distributed to 100 locations, and contains 150 entries."

	uri <- "hdl:11529/10781"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "42nd International Durum Screening Nursery",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "yield",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-10-31",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 70,
		carob_effort = 0.2
	)

	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	d <- proc_wheat(ff)
	# 42IDSN_3 (Austria) reports 1-11 heading values rather than days after sowing
	d$wide$heading_days[d$wide$heading_days < 25] <- NA
	# Single 10x typo in 42IDSN_39 (47916.5 kg/ha; site median 5750 kg/ha)
	d$wide$yield[d$wide$yield > 40000] <- NA
	carobiner::write_files(path, meta, d$wide, d$long)
}

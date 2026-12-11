# R script for "carob"
# license: GPL (>=3)

## NOTES
# International wheat nursery processed with proc_wheat (RawData, Loc_data, EnvData).
# Coordinates and country come from those files. geo_from_source is set inside proc_wheat.

## ISSUES
# Occ 88 (CCS HAU, Hissar, India) recorded SPACE_BTN_ROWS_HARVESTED = 2 cm (typo for 20 cm), giving harvested area 0.1 m2 and YIELD_FACTOR = 100 (10x too high; yields 3-100 t/ha, median 50 t/ha); divided Occ 88 yield by 10 and corrected sampled_plot_area to 1.0 m2.

carob_script <- function(path) {

"37th International Durum Screening Nursery

International Durum Screening Nursery (IDSN) distributes diverse CIMMYT-bred spring durum wheat germplasm adapted to irrigated and variable moisture stressed environments. Disease resistance and high industrial pasta quality are essential traits possessed in this germplasm. It is distributed to 100 locations, and contains 150 entries."

	uri <- "hdl:11529/10548374"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIMMYT",
		publication = NA,
		project = "37th International Durum Screening Nursery",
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
	# Occ 88 (Hissar, India): SPACE_BTN_ROWS_HARVESTED = 2 cm (typo for 20 cm) gave 0.1 m2 harvested area and 10x YIELD_FACTOR = 100
	i <- which(d$wide$trial_id == "37IDSN_88")
	d$wide$yield[i] <- d$wide$yield[i] / 10
	d$wide$sampled_plot_area[i] <- 1.0
	carobiner::write_files(path, meta, d$wide, d$long)
}


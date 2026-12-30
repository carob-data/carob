# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/10548520, which is kept. The archive of this dataset (10th Harvest Plus Yield Trial) has the data files of the 11th Harvest Plus Advanced Nursery.
# The raw data files are identical, and so are all records and long records. Reconsider if the publisher adds the right files.

## NOTES
# International wheat nursery processed with proc_wheat (RawData, Loc_data, EnvData).

## ISSUES
# write_files: out of bounds: grain_Zn (14, 49.3). NA detected: yield.

carob_script <- function(path) {

"10th Harvest Plus Yield Trial

The Harvest Plus Yield Trial (HPYT) contains spring bread wheat (Triticum aestivum) germplasm adapted to ME1 (Optimally Irrigated, low rainfall environment) and ME5 (Warmer area environment) environments. It has total 50 entries with 2 replications, white grain color and distributed to more than 70 locations."

	uri <- "hdl:11529/10548537"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "10th Harvest Plus Yield Trial",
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
	carobiner::write_files(path, meta, d$wide, d$long)
}

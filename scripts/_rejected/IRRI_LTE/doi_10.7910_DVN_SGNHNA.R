# R script for "carob"
# license: GPL (>=3)

## DUPLICATE: superseded by doi:10.7910/DVN/HKX9SF

carob_script <- function(path) {

"
Replication Data: IRRI Long Term Continuous Cropping Experiment 1994

This study contains grain yield data collected from IRRI's long term continuous cropping experiment, 1994
"

	uri <- "doi:10.7910/DVN/SGNHNA"
	group <- "agronomy"

	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = "IRRI LTCCE",
		data_type = "experiment",
		response_vars = "yield",
		treatment_vars = "season;variety_code;N_fertilizer",
		carob_contributor = "Robert Hijmans",
		carob_effort = NA,
		carob_date = "2024-07-13"
	)
	

	irri_lte <- carobiner::get_function("IRRI_LTE", path, group)
	d <- irri_lte(ff, path)


	carobiner::write_files(path, meta, d$x, notes = d$comm)
}

# R script for "carob"
# license: GPLv3

## NOTES
# IITA cassava breeding trial (Cassavabase export); processed with the shared process_cassava() function.

## ISSUES
# out of bounds: fwy_storage (0, 65200)
# NA detected: yield

carob_script <- function(path) {

"
Clonal Evaluation trial (362 clones) in Tchad in 1996/97 Breeding Season
"

	uri <- "doi:10.25502/svsy-5k80"
	group <- "varieties_cassava"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-10-29",
		carob_LLM = "Cursor Claude Opus 5.5",
		carob_completion = 90,
		carob_effort = NA,
		notes = NA
	)

	process_cassava <- carobiner::get_function("process_cassava", path, group)
	d <- process_cassava(ff)
	# Coordinates of Bébédjia Research Station (8°40'N, 16°33'E, near Moundou)
	d$records$longitude <- 16.55
	d$records$latitude <- 8.66667
	d$records$geo_from_source <- FALSE
	carobiner::write_files(path, meta, d$records, d$timerecs)
}


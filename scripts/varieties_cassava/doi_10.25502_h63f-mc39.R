# R script for "carob"
# license: GPLv3

## NOTES
# IITA cassava breeding trial (Cassavabase export); processed with the shared process_cassava() function.

## ISSUES
# out of bounds: yield_moisture (54.1, 99)
# NA detected: yield

carob_script <- function(path) {

"
Genetic gain (227 clones) in JOS 1999-2000 Breeding Season (old trial name was Cassava Jos 1999/00)
"

	issues <- "
	Dry yield without dry matter content is mostly 3, 5 or 7, probably a score; dmy_storage kept as reported.
"

	uri <- "doi:10.25502/h63f-mc39"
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
	carobiner::write_files(path, meta, d$records, d$timerecs, issues=issues)
}


# R script for "carob"
# license: GPLv3

## REJECTED
# Duplicate of doi:10.25502/5NFP-WX41, which is kept. The same 100 plots with the same yields (Moniya, 2006).
# The dry yield and the harvest index are swapped in the source file of this dataset.

## NOTES
# IITA cassava breeding trial (Cassavabase export); processed with the shared process_cassava() function.

## ISSUES
# NA detected: yield

carob_script <- function(path) {

"
Uniform yield trial using 25 clones in Moniya for 2006 breeding season
"

	uri <- "doi:10.25502/zw28-af12"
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
	carobiner::write_files(path, meta, d$records, d$timerecs)
}


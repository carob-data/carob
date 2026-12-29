# R script for "carob"
# license: GPLv3

carob_script <- function(path) {

"Assessment of Varieties of Cassava for high yield, high dry matter and disease resistance using Uniform Yield Trial (30 clones) in Ibadan 2014/15 Breeding Season"
  
	issues <- "
	Dry yield in the source is about 0.1 * fresh yield * dry matter content; dmy_storage kept as reported.
"

	uri <- "doi:10.25502/Y45Z-CV41"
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
		carob_effort = NA,
		carob_date = "2024-09-18",
		notes = NA
	)

	process_cassava <- carobiner::get_function("process_cassava", path, group)
	d <- process_cassava(ff)
	carobiner::write_files(path, meta, d$records, d$timerecs, issues=issues)
}


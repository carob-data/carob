# R script for "carob"
# license: GPLv3

carob_script <- function(path) {

"Assessment of Cassava varieties (ESARC) in a Uniformed Yield Trial to test their performance  in Nigeria,West Africa (33 clones) in Ubiaja 2006/2007 Breeding Season"
  
	issues <- "
	harvest_index in the source is not a ratio (it is the fresh root yield / 1.6); set to NA.
	Dry matter content in the source is 2 or 3, probably a score, so yield_moisture is wrong; kept as reported.
"

	uri <- "doi:10.25502/ME35-HJ57"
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
	# not a ratio of root and total yield, see issues
	d$records$harvest_index <- as.numeric(NA)
	carobiner::write_files(path, meta, d$records, d$timerecs, issues=issues)
}


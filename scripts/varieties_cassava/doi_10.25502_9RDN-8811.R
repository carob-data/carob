# R script for "carob"
# license: GPLv3

carob_script <- function(path) {
  
"Assessment of Varieties of Cassava for high yield, disease resistance in a Uniform Yield Trial (12 clones) in bengeu niger 1996/97 Breeding Season"
  
	uri <- "doi:10.25502/9RDN-8811"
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
		carob_date = "2024-09-16",
		notes = NA
	)

	process_cassava <- carobiner::get_function("process_cassava", path, group)
	d <- process_cassava(ff)
	# Title states "in bengeu niger" (Bengou, Niger); source gave country centroid
	d$records$location <- "Bengou"
	d$records$longitude <- 3.59347
	d$records$latitude <- 11.9827
	d$records$geo_from_source <- FALSE
	carobiner::write_files(path, meta, d$records, d$timerecs)
}


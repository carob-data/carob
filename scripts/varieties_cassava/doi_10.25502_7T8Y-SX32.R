# R script for "carob"
# license: GPLv3

carob_script <- function(path) {
  
"Assessment of Varieties of Cassava for high yield, disease resistance in a Uniform Yield Trial (13 clones) in Adeta, Togo 1998/99 Breeding Season"
  
	issues <- "
	harvest_index in the source is not a ratio (it is half the fresh root yield); set to NA.
"

	uri <- "doi:10.25502/7T8Y-SX32"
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
	# not a ratio of root and total yield, see issues
	d$records$harvest_index <- as.numeric(NA)
	carobiner::write_files(path, meta, d$records, d$timerecs, issues=issues)
}


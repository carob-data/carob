# R script for "carob"
# license: GPLv3

carob_script <- function(path) {

"Assessment of Varieties of Cassava for high yield  in a Advanced yeild Trial (16 clones) at Tchad in  1997/98 Breeding Season"
  
	uri <- "doi:10.25502/2RHW-9T65"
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
	d$records$country <- "Chad"
	# Coordinates of Bébédjia Research Station (8°40'N, 16°33'E, near Moundou)
	d$records$longitude <- 16.55
	d$records$latitude <- 8.66667
	d$records$geo_from_source <- FALSE
	carobiner::write_files(path, meta, d$records, d$timerecs)
}


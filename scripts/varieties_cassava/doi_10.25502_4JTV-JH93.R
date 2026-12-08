# R script for "carob"
# license: GPLv3

carob_script <- function(path) {

"8 clones established in Upland Savanah advanced yield trial in Kiyaka, DRC for the 2019/2020 breeding season."
  
	uri <- "doi:10.25502/4JTV-JH93"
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
	# Coordinates of Kiyaka, DRC (source gave country centroid)
	d$records$longitude <- 18.986
	d$records$latitude <- -5.339
	d$records$geo_from_source <- FALSE
	carobiner::write_files(path, meta, d$records, d$timerecs)
}


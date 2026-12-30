# R script for "carob"
# license: GPLv3

## REJECTED
# Duplicate of doi:10.25502/Q1B8-SN60, which is kept. The same 120 plots with the same values, including the disease scores (Ibadan, 1999).
# 10 plots have another variety name; it is not known which one is right.

carob_script <- function(path) {

"Assessment of cassava varieties(diploid) in a Uniform Yied trial in Ibadan (30 clones) 1999/2000 Breeding Season"
  
	uri <- "doi:10.25502/DG27-8810"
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
	carobiner::write_files(path, meta, d$records, d$timerecs)
}


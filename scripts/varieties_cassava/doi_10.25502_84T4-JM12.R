# R script for "carob"
# license: GPLv3

carob_script <- function(path) {
  
"Assessment of Varieties of Cassava for high yield, disease resistance in a Uniform Yield Trial (18 clones) in Nyankpala, Ghana 1996/97 Breeding Season"

issues <- "
	64 yields and harvest indices are the same as in doi:10.25502/4FAX-MS04, but most varieties and the year differ. It is not clear which dataset is right.
"
  
	uri <- "doi:10.25502/84T4-JM12"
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
	carobiner::write_files(path, meta, d$records, d$timerecs, issues=issues)
}


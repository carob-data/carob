# R script for "carob"
# license: GPLv3

## REJECTED
# Duplicate of doi:10.25502/0BFF-0E81, which is kept. The same 80 plots (Ibadan, 1999).
# The dry yield and the harvest index are swapped in the source file of this dataset, and it has no dry matter content.

carob_script <- function(path) {

"Assessment of Varieties of Cassava for high yield and disease resistance using Uniform Yield Trial (20 clones) in F Paddy, Ibadan 1999/2000 Breeding Season"
  
	uri <- "doi:10.25502/QR8G-0554"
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


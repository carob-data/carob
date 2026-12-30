# R script for "carob"
# license: GPLv3

## REJECTED
# Duplicate of doi:10.25502/YYRC-CR97, which is kept. The same 386 plots with the same yields (Ubiaja, 1999). The dry yield and harvest index have one decimal less here.
# The planting date is 1999-04-15 here and 1999-06-14 in YYRC-CR97. 15 plots have another variety name. It is not known which ones are right.

carob_script <- function(path) {

"Assessment of Varieties of Cassava for high yield and disease resistance using improved germplasm lines (384 clones) at Ubiaja 1999/2000 Breeding Season"
  
	uri <- "doi:10.25502/YFP2-TF77"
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


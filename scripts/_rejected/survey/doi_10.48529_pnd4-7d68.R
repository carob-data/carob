# R script for "carob"

## REJECTED
# The World Bank catalog for doi:10.48529/pnd4-7d68 says the microdata are not available through this catalog.

carob_script <- function(path) {

"Uganda: National Panel Survey 2005-2009"
	
	if (is.null(carobiner::usr_pwd(path, "LSMS"))) return(TRUE)

	uri <- "doi:10.48529/pnd4-7d68"
	group <- "LSMS"
	ff  <- carobiner::get_data(uri, path, group, protocol="LSMS")

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		publication = NA,
		carob_contributor = "Robert Hijmans",
		data_organization = "xxx;WB",
		data_citation = "",		
		carob_completion = 0,
		carob_effort = NA,
		carob_date = "2025-05-14"
	)

	return(TRUE)
	carobiner::write_files(path, meta, d)
}




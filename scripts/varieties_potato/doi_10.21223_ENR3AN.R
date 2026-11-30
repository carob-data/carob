# R script for "carob"
# license: GPL (>=3)

## ISSUES
## weather data is missing 


carob_script <- function(path) {

"
Dataset for: Potato NPT Trials Amidst Prolonged Rains in Kenyan Regions - April 2009

The Potato NPT Trials Amidst Prolonged Rains in Kenyan Regions took place in April of 2009 in various locations including Kibirichia, Kisima, Molo, Naraok, Oljoro, Tigoni, Baraka, and Limuru. The study was conducted under a randomized complete block design (RCBD) with eight potato clones and four replications, aiming to assess the performance of these clones in challenging weather conditions characterized by extended periods of rainfall.
"

	uri <- "doi:10.21223/ENR3AN"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_marketable", 
		notes = NA,
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-08-24",
		carob_completion = 100,	
		carob_effort = 2
	)

	process <- carobiner::get_function("process_cip_lbvars", path, group)

	ff1 <- grep("xls$", ff[grepl("^PTYL", basename(ff))], value=TRUE)
	d <- lapply(ff1, process)
	d <- do.call(carobiner::bindr, d)

	d$adm1 <- carobiner::fix_name(d$adm1, "title")
	d$adm2 <- carobiner::fix_name(d$adm2, "title")
	d$location <- carobiner::fix_name(d$location, "title")
	d$on_farm <- TRUE
	d$irrigated <- NA
	d$yield_part <- "tubers"
	d$yield_isfresh <- NA

	carobiner::write_files(path, meta, d)
}

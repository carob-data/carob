# R script for "carob"

carob_script <- function(path) {

"CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Temperature Wheat Yield Trial (HTWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to Mega-environment 1 (ME1) which represents high temperature areas. (2018)"

	uri <- "hdl:11529/10548314"
	group <- "varieties_wheat"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=0,
		project="High Temperature Wheat Yield Trial",
		publication = NA,
		data_organization = "CIMMYT",
		carob_contributor="Andrew Sila",
		carob_effort = NA,
		carob_date="2023-05-03",
		data_type="on-station experiment",
		response_vars = "yield",
		treatment_vars = "variety_code"
	)


	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	d <- proc_wheat(ff)

	d$wide$harvest_date[which(d$wide$harvest_date == "2049-06-12")] <- "2019-06-12"
	# Occ 107 (India, Wheat Res. Unit, sown 2018-11-27, heading ~63 d): 2019-01-04 is a DD/MM swap of 01/04/2019 (2019-04-01)
	d$wide$harvest_date[which(d$wide$trial_id == "17TH HIGH TEMPERATURE WHEAT YT_107" & d$wide$harvest_date == "2019-01-04")] <- "2019-04-01"

	carobiner::write_files(path, meta, d$wide, d$long)
}

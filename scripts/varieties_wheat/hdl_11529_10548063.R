# R script for "carob"

carob_script <- function(path) {

"CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Temperature Wheat Yield Trial (HTWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to Mega-environment 1 (ME1) which represents high temperature areas. (2016)"

	uri <- "hdl:11529/10548063"
	group <- "varieties_wheat"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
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

	# Occ 136 (Shandaweel, Cycle 2016): SOWING_DATE "Jan 30 2016" with harvest 2017-05-14 (470 d);
	# heading_days range 89-120 d (median 97.5 d) rules out 2017-01-30 (120 d would fall after harvest)
	# and points to late 2016 (like other Egypt sites planted Nov 2016), so fall back to Cycle "2016"
	i <- which(d$wide$trial_id == "15TH HIGH TEMPERATURE WHEAT YT_136" & d$wide$planting_date == "2016-01-30")
	d$wide$planting_date[i] <- "2016"

	carobiner::write_files(path, meta, d$wide, d$long)
}


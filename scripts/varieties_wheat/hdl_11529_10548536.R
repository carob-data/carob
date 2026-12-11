# R script for "carob"


carob_script <- function(path) {

"
CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Temperature Wheat Yield Trial (HTWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to Mega-environment 1 (ME1) which represents high temperature areas. (2019)
"
  uri <- "hdl:11529/10548536"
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
	# Occ 114 (Assiut, sown 2019-11-21, heading ~97 d): harvest_date 2020-11-28 (373 d) has wrong month/year
	d$wide$harvest_date[which(d$wide$trial_id == "18TH HIGH TEMPERATURE WHEAT YT_114" & d$wide$harvest_date == "2020-11-28")] <- NA_character_
	carobiner::write_files(path, meta, d$wide, d$long)
}

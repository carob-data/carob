# R script for "carob"



carob_script <- function(path) {

"
	The Semi-Arid Wheat Yield Trial (SAWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to low rainfall, drought prone environments typically receiving less than 500 mm of water available during the cropping cycle. The combination of water-use efficiency and water responsive broad adaptation plus yield potential is important in drought environments where rainfall is frequently erratic across and within years. Stripe rust, leaf rust and stem rust, root rots, nematodes, and bunts are the key biotic constraints. Typical target environments include winter rain or Mediterranean-type drought associated with post-flowering moisture stress and heat stress such as those found at Aleppo (Syria), Settat (Morocco) and Marcos Juarez (Argentina), all classified by CIMMYT within Wheat Mega Environment 4 (Low rainfall, semi-arid environment; ME4: SA). It is distributed to 150 locations, and contains 50 entries. (2005)"

	uri <- "hdl:11529/10548693"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
	   project="Semi-Arid Wheat Yield Trial",	   
	   publication=NA,
	   data_organization = "CIMMYT",
	   carob_contributor="Robert Hijmans",
	   carob_effort = NA,
	   carob_date="2023-06-30",
	   data_type="on-station experiment",
		response_vars = "yield",
		treatment_vars = "variety_code"
 	)



	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	d <- proc_wheat(ff)
	# Occ 62 (Diyarbakir, Cycle 2021, emergence 2021-12-10, harvest 2022-06-15): sowing 2021-01-12 is a DD/MM swap of 01/12/2021 (2021-12-01)
	d$wide$planting_date[which(d$wide$trial_id == "29TH SEMI-ARID WHEAT YT_62" & d$wide$planting_date == "2021-01-12")] <- "2021-12-01"
	carobiner::write_files(path, meta, d$wide, d$long)
}


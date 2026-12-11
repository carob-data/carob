# R script for "carob"



carob_script <- function(path) {

"The Semi-Arid Wheat Yield Trial (SAWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to low rainfall, drought prone environments typically receiving less than 500 mm of water available during the cropping cycle. The combination of water-use efficiency and water responsive broad adaptation plus yield potential is important in drought environments where rainfall is frequently erratic across and within years. Stripe rust, leaf rust and stem rust, root rots, nematodes, and bunts are the key biotic constraints. Typical target environments include winter rain or Mediterranean-type drought associated with post-flowering moisture stress and heat stress such as those found at Aleppo (Syria), Settat (Morocco) and Marcos Juarez (Argentina), all classified by CIMMYT within Wheat Mega Environment 4 (Low rainfall, semi-arid environment; ME4: SA). It is distributed to 150 locations, and contains 50 entries. (2018)"

	uri <- "hdl:11529/10548535"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=0,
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
	# Occ 109 (Urdokhan, Cycle 2019, harvested 2020-06-10, heading ~145 d): year typos in sowing (2014) and emergence (2020)
	i <- which(d$wide$trial_id == "27TH SEMI-ARID WHEAT YT_109" & d$wide$planting_date == "2014-11-25")
	d$wide$planting_date[i] <- "2019-11-25"
	d$wide$emergence_date[i] <- "2019-12-20"
	carobiner::write_files(path, meta, d$wide, d$long)
}


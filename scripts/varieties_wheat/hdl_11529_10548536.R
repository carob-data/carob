# R script for "carob"
# ISSUE
# 3 stations have whole-degree coordinates. Ankara Universty Haymana (Turkey; source 39°60'N 32°60'E, invalid minutes) was re-geocoded to Haymana town (link inline).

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
	
	# coordinates with 0 minutes in source become whole degrees; may be missing minutes (up to ~1 degree ~ 111 km)
	d$wide$geo_uncertainty <- as.numeric(NA)
	i <- which(d$wide$latitude %% 1 == 0 | d$wide$longitude %% 1 == 0)
	d$wide$geo_uncertainty[i] <- 111000
	
	i <- d$wide$country == "Turkey" & d$wide$location == "Ankara Universty Haymana"
	d$wide$latitude[i] <- 39.43111                                                  # https://en.wikipedia.org/wiki/Haymana
	d$wide$longitude[i] <- 32.49556
	d$wide$geo_from_source[i] <- FALSE
	d$wide$geo_uncertainty[i] <- 10000                                              # source gave 39°60'N 32°60'E (invalid minutes); Haymana town used, research farm not located
	
	carobiner::write_files(path, meta, d$wide, d$long)
}

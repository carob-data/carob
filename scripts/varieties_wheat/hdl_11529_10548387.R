# R script for "carob"
#	ISSUE
# 4 stations have whole-degree coordinates. Giza Res. Inst. (Egypt; source 31N 30E) and Ankara Universty Haymana (Turkey; source 39°60'N 32°60'E, invalid minutes) were re-geocoded to town level (links inline)


carob_script <- function(path) {
  
"The WYCYT international nurseries are the result of research conducted to raise the yield potential of spring wheat through the strategic crossing of physiological traits related to source and sink potential in wheat. These trials have been phenotyped in the major wheat-growing mega environments through the International Wheat Improvement Network (IWIN) and the Cereal System Initiative for South Asia (CSISA) network, which included a total of 136 environments (site-year combinations) in major spring wheat-growing countries such as Bangladesh, China, Egypt, India, Iran, Mexico, Nepal, and Pakistan. (2019)"
  
	uri <- "hdl:11529/10548387"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication= NA,
		project="Wheat Yield Collaboration Yield Trial",
		data_type= "experiment",
		response_vars = "yield",
		treatment_vars = "variety_code",
		carob_contributor= "Robert Hijmans",
		carob_effort = NA,
		carob_date="2024-09-22"
	)
	
	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	d <- proc_wheat(ff)
	
	# coordinates with 0 minutes in source become whole degrees; may be missing minutes (up to ~1 degree ~ 111 km)
	d$wide$geo_uncertainty <- as.numeric(NA)
	i <- which(d$wide$latitude %% 1 == 0 | d$wide$longitude %% 1 == 0)
	d$wide$geo_uncertainty[i] <- 111000
	
	i <- d$wide$country == "Egypt" & d$wide$location == "Giza Res. Inst."
	d$wide$latitude[i] <- 30.00944 # https://www.geonames.org/360995
	d$wide$longitude[i] <- 31.20861
	d$wide$geo_from_source[i] <- FALSE
	d$wide$geo_uncertainty[i] <- 5000 # Giza city centre; institute location within Giza not known
	i <- d$wide$country == "Turkey" & d$wide$location == "Ankara Universty Haymana"
	d$wide$latitude[i] <- 39.43111 # https://en.wikipedia.org/wiki/Haymana
	d$wide$longitude[i] <- 32.49556
	d$wide$geo_from_source[i] <- FALSE
	d$wide$geo_uncertainty[i] <- 10000 # source gave 39°60'N 32°60'E (invalid minutes); Haymana town used, research farm not located
	
	carobiner::write_files(path, meta, d$wide, d$long)
}


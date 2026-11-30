# R script for "carob"

# ISSUE
# 7 stations have 0 minutes in latitude or longitude in the Loc_data file, giving whole-degree coordinates. 
# Giza Res. Inst. (Egypt; source 31N 30E) was re-geocoded to Giza city (link inline). 
# Rars Shillangami Nagaon (India) longitude 90°45'E appears wrong; Nagaon is near 92.7E (~190 km east). Possibly a typo for 92°45'; not changed because no published station coordinates were found.

carob_script <- function(path) {
  
"CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Rainfall Wheat Screening Nursery (HRWSN) contains spring bread wheat (Triticum aestivum) germplasm adapted to high rainfall areas (Mega-environment 2). (2019)"
	
	uri <- "hdl:11529/10548523"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		project="High Rainfall Wheat Screening Nursery",
		publication = NA,
		data_organization = "CIMMYT",
		carob_contributor="Mitchelle Njukuya",
		carob_effort = NA,
		carob_date="2024-06-04",	 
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
	
	i <- d$wide$country == "Egypt" & d$wide$location == "Giza Res. Inst."
	d$wide$latitude[i] <- 30.00944                                             # https://www.geonames.org/360995
	d$wide$longitude[i] <- 31.20861
	d$wide$geo_from_source[i] <- FALSE
	d$wide$geo_uncertainty[i] <- 5000                                          # Giza city centre; institute location within Giza not known
	
	carobiner::write_files(path, meta, d$wide, d$long)
}

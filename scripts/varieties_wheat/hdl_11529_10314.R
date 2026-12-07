# R script for "carob"

carob_script <- function(path) {

"The Semi-Arid Wheat Yield Trial (SAWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to low rainfall, drought prone environments typically receiving less than 500 mm of water available during the cropping cycle. The combination of water-use efficiency and water responsive broad adaptation plus yield potential is important in drought environments where rainfall is frequently erratic across and within years. Stripe rust, leaf rust and stem rust, root rots, nematodes, and bunts are the key biotic constraints. Typical target environments include winter rain or Mediterranean-type drought associated with post-flowering moisture stress and heat stress such as those found at Aleppo (Syria), Settat (Morocco) and Marcos Juarez (Argentina), all classified by CIMMYT within Wheat Mega Environment 4 (Low rainfall, semi-arid environment; ME4: SA). It is distributed to 150 locations, and contains 50 entries. (2005)
"

	uri <- "hdl:11529/10314"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=7, minor=1,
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
	
	d$wide$maturity_days[d$wide$maturity_days > 400] <- NA
	
	# Fix misplaced coordinates sourced from GeoNames
	# Gemmeiza A.R.S. (Egypt)  -> lon/lat were swapped
	# https://www.geonames.org/360993
	# https://www.geonames.org/1185128
	
	geo_fix <- data.frame(
		country  = c("Egypt", "Bangladesh"),
		location = c("Gemmeiza A.R.S.", "Rajshahi A.R.S."),
		lon_new  = c(31.1256, 88.6011),
		lat_new  = c(30.7892, 24.3739)
	)
	
	w <- d$wide
	i <- match(paste(w$country, w$location), paste(geo_fix$country, geo_fix$location))
	k <- !is.na(i)
	w$longitude[k] <- geo_fix$lon_new[i[k]] 
	w$latitude[k]  <- geo_fix$lat_new[i[k]] 
	d$wide <- w
	
	carobiner::write_files(path, meta, d$wide, d$long)
}


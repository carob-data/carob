# R script for "carob"


carob_script <- function(path) {

"
The Elite Selection Wheat Yield Trial (ESWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to Mega-environment 1 (ME1) which represents the optimally irrigated, low rainfall areas. Major stresses include leaf, stem and yellow rusts, Karnal bunt, and lodging. Representative areas include the Gangetic Valley (India), the Indus Valley (Pakistan), the Nile Valley (Egypt), irrigated river valleys in parts of China (e.g. Chengdu), and the Yaqui Valley (Mexico). This ME encompasses 36 million hectares spread primarily over Asia and Africa between 350S -350N latitudes. White (amber)-grained types are preferred by consumers of wheat in the vast majority of the areas. It is distributed to upto 200 locations and contains 50 entries. (2008)
"
  uri <- "hdl:11529/10400"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=0,
	   project="Elite Selection Wheat Yield Trial",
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
	
	# Fix misplaced coordinates sourced from GeoNames 
	# https://www.geonames.org/349808
	# https://www.geonames.org/360993
	# https://www.geonames.org/3182879
	# https://www.geonames.org/7965656
	# https://www.geonames.org/373769
	# https://www.geonames.org/7932530
	
	geo_fix <- data.frame(
		country  = c("Egypt", "Egypt", "Italy", "Nepal", "Sudan", "Zambia"),
		location = c("Sakha", "Gemmeiza A.R.S.", "Argelato", "Khumaltar A.R.I.",
					 "Hudeiba", "Mt Makulu Research Sta"),
		lon_new  = c(30.9472, 31.1256, 11.3436, 85.3289, 33.9333, 28.2717),
		lat_new  = c(31.0889, 30.7892, 44.6401, 27.6547, 17.5500, -15.5706)
	)
	
	w <- d$wide
	i <- match(paste(w$country, w$location), paste(geo_fix$country, geo_fix$location))
	k <- !is.na(i)
	w$longitude[k] <- geo_fix$lon_new[i[k]]
	w$latitude[k]  <- geo_fix$lat_new[i[k]]
	d$wide <- w
	
	carobiner::write_files(path, meta, d$wide, d$long)
}

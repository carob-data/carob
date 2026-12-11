# R script for "carob"


carob_script <- function(path) {
  
"CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Rainfall Wheat Yield Trial (HRWYT) contains very top-yielding advance lines of spring bread wheat (Triticum aestivum) germplasm adapted to high rainfall, Wheat Mega-environment 2 (ME2HR). (2017)"
  
    
	uri <- "hdl:11529/10548195"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=3,
		project="High Rainfall Wheat Yield Trial",		 
		publication=NA,
		data_organization = "CIMMYT",
		carob_contributor="Robert Hijmans",
		carob_effort = NA,
		carob_date="2024-07-14",
		data_type="on-station experiment",
		response_vars = "yield",
		treatment_vars = "variety_code"
	)
	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	years <- gsub(".xlsx", "", grep("HRWYT.xlsx", basename(ff), value=TRUE))
	
	maxid <- 0
	x <- lapply(years, \(y) {
		f <- ff[grep(paste0("^", y), basename(ff))]
		d <- proc_wheat(f)
		d$wide$record_id <- d$wide$record_id + maxid
		d$long$record_id <- d$long$record_id + maxid
		maxid <<- max(d$wide$record_id)
		d
	})
	
	dlong <- do.call(carobiner::bindr, lapply(x, \(d) d[["long"]]))
	dwide <- do.call(carobiner::bindr, lapply(x, \(d) d[["wide"]]))
	dlong$record_id <- as.integer(dlong$record_id)
	dwide$record_id <- as.integer(dwide$record_id)
	
	d <- list(long=dlong, wide=dwide)
	
	d$wide$planting_date[which(d$wide$planting_date == "92-93")] <- "1992"
	d$wide$planting_date[which(d$wide$planting_date == "96-97")] <- "1996"
	d$wide$planting_date[which(d$wide$planting_date == "97-98")] <- "1997"
	d$wide$planting_date[which(d$wide$planting_date == "99-00")] <- "1999"
	d$wide$planting_date[which(d$wide$planting_date == "00-01")] <- "2000"

	# Occ 42 (Tel Hadya, Cycle 00-01): SOWING_DATE "Jan 5 2000" is a new-year typo for 2001-01-05
	# (EMERGENCE_DATE is Jan 11 2001, harvest is Jun 23 2001, median maturity_days = 134)
	i <- which(d$wide$trial_id == "8HRWYT_42" & d$wide$planting_date == "2000-01-05")
	d$wide$planting_date[i] <- "2001-01-05"

	d$wide$soil_pH[which(d$wide$soil_pH == 60)] <- 6.0
	
	carobiner::write_files(path, meta, d$wide, d$long)
}


	
	

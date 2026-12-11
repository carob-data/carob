# R script for "carob"


carob_script <- function(path) {
  
"CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Rainfall Wheat Screening Nursery (HRWSN) contains spring bread wheat (Triticum aestivum) germplasm adapted to high rainfall areas (Mega-environment 2). (2017)"
  
    
	uri <- "hdl:11529/10548249"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		project="High Rainfall Wheat Screening Nursery",		 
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

	years <- gsub(".xlsx", "", grep("HRWSN.xlsx", basename(ff), value=TRUE))
	
	maxid <- 0
	dd <- lapply(years, \(y) {
		f <- ff[grep(paste0("^", y), basename(ff))]
		d <- proc_wheat(f)
		d$wide$record_id <- d$wide$record_id + maxid
		d$long$record_id <- d$long$record_id + maxid
		maxid <<- max(d$wide$record_id)		
		d		
	})
	
	dlong <- do.call(carobiner::bindr, lapply(dd, \(x) x[["long"]]))
	dwide <- do.call(carobiner::bindr, lapply(dd, \(x) x[["wide"]]))
	dlong$record_id <- as.integer(dlong$record_id)
	dwide$record_id <- as.integer(dwide$record_id)
	d <- list(long=dlong, wide=dwide)
	
	d$wide$emergence_date[which(d$wide$emergence_date == "2026-08-26")] <- "2001-08-26"

	# Convert YY-YY cycle strings (91-92 .. 00-01) used when sowing_date is absent
	i <- grep("^00-..$", d$wide$planting_date)
	d$wide$planting_date[i] <- "2000"
	i <- grep("^..-..$", d$wide$planting_date)
	d$wide$planting_date[i] <- paste0("19", substr(d$wide$planting_date[i], 1, 2))

	# 11HRWSN Occ 70 (Italy): EMERGENCE_DATE (2003-12-20) was pasted into HARVEST_STARTING_DATE; HARVEST_FINISHING_DATE is 2004-06-18
	d$wide$harvest_date[which(d$wide$trial_id == "11HRWSN_70" & d$wide$harvest_date == "2003-12-20")] <- "2004-06-18"
	# 12HRWSN Occ 29 (Gimenells, Cycle 2001, sown 2001-12-02, heading ~142 d): 2023-07-23 is a year typo for 2002-07-23
	d$wide$harvest_date[which(d$wide$trial_id == "12HRWSN_29" & d$wide$harvest_date == "2023-07-23")] <- "2002-07-23"
	# 8HRWSN Occ 24 (Labor Ovalle, Guatemala, sown 1997-06-20, heading ~68 d): 1998-11-25 is a 1-year typo for 1997-11-25
	d$wide$harvest_date[which(d$wide$trial_id == "8HRWSN_24" & d$wide$harvest_date == "1998-11-25")] <- "1997-11-25"
	
	carobiner::write_files(path, meta, d$wide, d$long)}

	
	

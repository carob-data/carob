# R script for "carob"

carob_script <- function(path) {

"The Semi-Arid Wheat Yield Trial (SAWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to low rainfall, drought prone environments typically receiving less than 500 mm of water available during the cropping cycle. The combination of water-use efficiency and water responsive broad adaptation plus yield potential is important in drought environments where rainfall is frequently erratic across and within years. Stripe rust, leaf rust and stem rust, root rots, nematodes, and bunts are the key biotic constraints. Typical target environments include winter rain or Mediterranean-type drought associated with post-flowering moisture stress and heat stress such as those found at Aleppo (Syria), Settat (Morocco) and Marcos Juarez (Argentina), all classified by CIMMYT within Wheat Mega Environment 4 (Low rainfall, semi-arid environment; ME4: SA). It is distributed to 150 locations, and contains 50 entries. (2002)"

	uri <- "hdl:11529/10876"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=6, minor=1,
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

	sets <- gsub("_RawData.xlsx", "", grep("RawData", basename(ff), value=TRUE))
	sets <- gsub("_RawData.xls", "", sets)

	proc_wheat <- carobiner::get_function("proc_wheat", path, group)

	maxid <- 0
	dd <- vector("list", length(sets))
	for (i in seq_along(sets)) {
		fs <- ff[grep(paste0("^", sets[i]), basename(ff))]
		d <- proc_wheat(fs)
		d$wide$record_id <- d$wide$record_id + maxid
		d$long$record_id <- d$long$record_id + maxid
		maxid <- max(d$wide$record_id)
		dd[[i]] <- d
	}

	dlong <- do.call(carobiner::bindr, lapply(dd, \(x) x[["long"]]))
	dwide <- do.call(carobiner::bindr, lapply(dd, \(x) x[["wide"]]))
	dlong$record_id <- as.integer(dlong$record_id)
	dwide$record_id <- as.integer(dwide$record_id)
	d <- list(long=dlong, wide=dwide)

	d$wide$soil_pH[which(d$wide$soil_pH > 20)] <- NA
	# 7SAWYT Occ 78 (Chuquisaca, Bolivia): SPACE_BTN_ROWS_SOWN entered as 0.25 m instead of 25 cm
	i <- which(d$wide$trial_id == "7SAWYT_78" & d$wide$row_spacing == 0.25)
	d$wide$row_spacing[i] <- 25

	i <- grep("^00-..$", d$wide$planting_date)
	d$wide$planting_date[i] <- "2000"
	i <- grep("^..-..$", d$wide$planting_date)
	d$wide$planting_date[i] <- paste0("19", substr(d$wide$planting_date[i], 1, 2))
	
	carobiner::write_files(path, meta, d$wide, d$long)
}


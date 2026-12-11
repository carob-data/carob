# R script for "carob"

# to do: extract more variables

carob_script <- function(path) {

"International Durum Screening Nursery (IDSN) distributes diverse CIMMYT-bred spring durum wheat germplasm adapted to irrigated and variable moisture stressed environments. Disease resistance and high industrial pasta quality are essential traits possessed in this germplasm. It is distributed to 100 locations, and contains 150 entries. (2002)"

	uri <- "hdl:11529/10905"
	group <- "varieties_wheat"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIMMYT",
		publication= NA,
		project="International Durum Screening Nursery",
		data_type= "experiment",
		response_vars = "yield",
		treatment_vars = "variety_code",
		carob_contributor= "Robert Hijmans",
		carob_effort = NA,
		carob_date="2024-03-26"
	)

	sets <- gsub("_RawData.xls", "", grep("RawData", basename(ff), value=TRUE))

	proc_wheat <- carobiner::get_function("proc_wheat", path, group)

	maxid <- 0
	dd <- vector("list", length(sets))
	for (i in seq_along(sets)) {
		fs <- grep(sets[i], ff, value=TRUE)
		d <- proc_wheat(fs)
		d$wide$record_id <- d$wide$record_id + maxid
		if (!is.null(d$long)) d$long$record_id <- d$long$record_id + maxid
		maxid <- max(d$wide$record_id)
		dd[[i]] <- d
	}
	dlong <- do.call(carobiner::bindr, lapply(dd, \(x) x[["long"]]))
	dwide <- do.call(carobiner::bindr, lapply(dd, \(x) x[["wide"]]))
	dlong$record_id <- as.integer(dlong$record_id)
	dwide$record_id <- as.integer(dwide$record_id)
	d <- list(long=dlong, wide=dwide)

	d$wide$crop <- "durum wheat"

	d$wide$soil_pH[which(d$wide$soil_pH < 2 | d$wide$soil_pH > 10)] <- NA
	# Single outlier in 22IDSN_60 (Harare, Zimbabwe; median 100 cm): 1100 cm
	d$wide$plant_height[which(d$wide$plant_height > 200)] <- NA_real_
	# Raw SOIL_PERCENT_ORGANIC_MATTER has 10x/100x decimal errors (35-96% OM -> 20.3-55.68% SOC) in 3 mineral-soil sites
	d$wide$soil_SOC[which(d$wide$soil_SOC > 20)] <- NA_real_

	# Convert YY-YY cycle strings (90-91 .. 00-01) used when sowing_date is absent
	i <- grep("^00-..$", d$wide$planting_date)
	d$wide$planting_date[i] <- "2000"
	i <- grep("^..-..$", d$wide$planting_date)
	d$wide$planting_date[i] <- paste0("19", substr(d$wide$planting_date[i], 1, 2))

	# 22IDSN Occ 70 (Onaizah, Saudi Arabia, Cycle 90-91, harvest 1991-05-01): sowing 1991-11-28 is a 1-year typo
	d$wide$planting_date[which(d$wide$trial_id == "22IDSN_70" & d$wide$planting_date == "1991-11-28")] <- "1990-11-28"
	# 30IDSN Occ 29 (Argelato, Italy, Cycle 98-99, harvest 1999-06-29, heading ~176 d): sowing/emergence 1997 are 1-year typos
	i <- which(d$wide$trial_id == "30IDSN_29" & d$wide$planting_date == "1997-10-30")
	d$wide$planting_date[i] <- "1998-10-30"
	d$wide$emergence_date[i] <- "1998-11-16"


	i <- which(d$wide$location == "Alameda Del Obispo" & d$wide$planting_date == "1994-11-23")
	d$wide$yield[i] <- 	d$wide$yield[i] / 100

	carobiner::write_files(path, meta, d$wide, d$long)
}



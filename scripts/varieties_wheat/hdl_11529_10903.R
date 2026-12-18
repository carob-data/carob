# R script for "carob"
# license: GPL (>=3)

## NOTES
# Embedded NUL bytes in 29TH IDYN_EnvData.xls are stripped before reading.
# 22IDYN_8 (cycle 90-91) sowing year 1991 corrected to 1990; 31IDYN_66 irrigation_amount (8018 mm) set to NA.

carob_script <- function(path) {

"International Durum Yield Nurseries are replicated yield trials designed to measure the yield potential and adaptation of superior CIMMYT-bred spring durum wheat germplasm that have been developed from tests conducted under irrigation and induced stressed cropping conditions in northwest Mexico. These materials have been subjected to numerous diseases (leaf, stem and yellow rust; Septoria tritici blotch) and varied growing environments. It is distributed to 70 locations, and contains 50 entries. (2002)"

	uri <- "hdl:11529/10903"
	group <- "varieties_wheat"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=2,
		data_organization = "CIMMYT",
		publication= NA,
		project="International Durum Yield Nursery",
		data_type= "experiment",
		response_vars = "yield",
		treatment_vars = "variety_code",
		carob_contributor= "Robert Hijmans",
		carob_effort = NA,
		carob_date="2024-03-26"
	)

	sets <- gsub("_RawData.xls", "", grep("RawData", basename(ff), value=TRUE))

	proc_wheat <- carobiner::get_function("proc_wheat", path, group)

	# Strip embedded NUL bytes from 29TH IDYN_EnvData.xls to avoid scan() warning
	i29 <- which(basename(ff) == "29TH IDYN_EnvData.xls")
	if (length(i29) == 1) {
		rb <- readBin(ff[i29], "raw", file.info(ff[i29])$size)
		if (any(rb == as.raw(0))) {
			tf <- file.path(tempdir(), basename(ff[i29]))
			writeBin(rb[rb != as.raw(0)], tf)
			on.exit(unlink(tf), add = TRUE)
			ff[i29] <- tf
		}
	}

	maxid <- 0
	dd <- vector("list", length(sets))
	for (i in seq_along(sets)) {
		fs <- grep(sets[i], ff, value=TRUE)
		d <- proc_wheat(fs)
		d$wide$record_id <- d$wide$record_id + maxid
		if (!is.null(d$long)) {
			d$long$record_id <- d$long$record_id + maxid
		}
		maxid <- max(d$wide$record_id)
		dd[[i]] <- d
	}
	dlong <- do.call(carobiner::bindr, lapply(dd, \(x) x[["long"]]))
	dwide <- do.call(carobiner::bindr, lapply(dd, \(x) x[["wide"]]))
	dlong$record_id <- as.integer(dlong$record_id)
	dwide$record_id <- as.integer(dwide$record_id)
	d <- list(long=dlong, wide=dwide)

	d$wide$crop <- "durum wheat"
	d$wide$soil_pH[d$wide$soil_pH < 2] <- NA
	# 31IDYN_66 (Saudi Arabia) reports 4112 + 3906 = 8018 mm irrigation (likely m3/ha or entry error)
	d$wide$irrigation_amount[d$wide$irrigation_amount > 5000] <- NA
	# 22IDYN_8 (Turkey, cycle 90-91) has sowing year typo 1991-11-16 with harvest 1991-07-01
	d$wide$planting_date[d$wide$trial_id == "22IDYN_8" & d$wide$planting_date == "1991-11-16"] <- "1990-11-16"

	pds <- c(paste0(80:98, "-", 81:99), "99-00", "00-01")
	rpl <- c(1980:1998, 1999, 2000)
	for (i in 1:length(pds)) d$wide$planting_date <- gsub(paste0("^", pds[i], "$"), rpl[i], d$wide$planting_date)

	carobiner::write_files(path, meta, d$wide, d$long)
}



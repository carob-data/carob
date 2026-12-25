# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sowing: sowing within a location and cropping cycle ("1st" or "2nd")

carob_script <- function(path) {

"
Wheat Blast Data for four CIMMYT wheat nurseries during the 2024 cropping cycle

Wheat head blast index (%) data for four CIMMYT nurseries (15HLBSN, 15HZAN, 41SAWSN, and 56IBWSN) is presented. Field trials took place in Quirusillas and Okinawa (Bolivia) and Jashore (Bangladesh) during the 2024 cycles. Two sowings were made in each location/cycle except for Quirusillas where only one sowing was made.
"

issues <- "
	15HZAN_WB.csv scores are labelled 2023, not the 2024 cycle of the dataset title.
	The abstract says one sowing at Quirusillas, but 15HZAN has two Quirusillas sowings.
	planting_date is the cycle year; at Quirusillas and Jashore the cycle starts the December before.
	No coordinates in the data; Quirusillas and Jashore are from the memory of an AI model.
"

notes <- "
	Missing: yield, yield_part, yield_moisture, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
	Wheat head blast index = incidence x severity of 10 tagged spikes, 21 days after inoculation.
	The index (0-100%) is stored in disease_severity with severity_scale = \"0-100%\"; 0 is a score, not missing.
	One record per entry and trial; each nursery x location x cycle x sowing is a trial_id.
	Sel_Hist (selection history) is variety, Cross is variety_pedigree, GID is variety_code.
	Entries with Cross \"LOCAL CHECK\" have no name or pedigree; they get variety_traits = \"local check\".
	The local checks all share GID 304660, so they cannot be told apart between locations.
	Entries without a blast score in a trial are dropped; they have no other data.
	Index values are rounded to two decimals (the raw values are unrounded incidence x severity ratios).
	Elevations are from He et al. 2020 (doi:10.1007/s00122-020-03624-x), which uses the same three sites.
	Okinawa Uno is georeferenced from Wikipedia; Quirusillas and Jashore from the memory of an AI model.
	NOT PROCESSED
	Cid, Sid in each *_WB.csv: internal CIMMYT cross and source identifiers (GID is kept in variety_code).
	Trailing empty columns in 15HZAN_WB.csv.
	Data Dictionary_Template_XHe.xlsx: describes the columns; it has no additional measurements.
"

	uri <- "doi:10.71682/10549333"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; INIAF; BWMRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "15HLBSN_WB.csv"]
	f2 <- ff[basename(ff) == "15HZAN_WB.csv"]
	f3 <- ff[basename(ff) == "41SAWSN_WB.csv"]
	f4 <- ff[basename(ff) == "56IBWSN_WB.csv"]

	# the files start with a UTF-8 byte order mark, so the first column name needs fileEncoding
	r1 <- utils::read.csv(f1, fileEncoding="UTF-8-BOM", na.strings=c("", "NA", "."))
	r2 <- utils::read.csv(f2, fileEncoding="UTF-8-BOM", na.strings=c("", "NA", "."))
	r3 <- utils::read.csv(f3, fileEncoding="UTF-8-BOM", na.strings=c("", "NA", "."))
	r4 <- utils::read.csv(f4, fileEncoding="UTF-8-BOM", na.strings=c("", "NA", "."))

	# the files have no coordinates; elevations are from He et al. (2020) doi:10.1007/s00122-020-03624-x
	sites <- data.frame(
		location = c("Jashore", "Okinawa", "Quirusillas"),
		country = c("Bangladesh", "Bolivia", "Bolivia"),
		adm1 = c("Khulna", "Santa Cruz", "Santa Cruz"),
		adm2 = c("Jashore", "Warnes", "Florida"),
		site = c("BWMRI Regional Station", "Okinawa Uno", "Quirusillas"),
		latitude = c(23.185, -17.219, -18.338),
		longitude = c(89.188, -62.895, -63.956),
		elevation = c(7, 267, 1496),
		geo_uncertainty = c(5000, 5000, 5000),
		geo_source = c("LLM memory", "https://en.wikipedia.org/wiki/Okinawa_Uno", "LLM memory")
	)

	# each file is one nursery; the blast scores are one column per location, cycle year and sowing
	one <- function(r, nursery) {
		ent <- if ("Entry" %in% names(r)) r$Entry else r$Ent
		scores <- grep("_sowing$", names(r), value=TRUE)
		parts <- lapply(scores, function(nm) {
			b <- strsplit(nm, "_")[[1]]
			data.frame(
				trial_id = paste(nursery, sub("_sowing$", "", nm), sep="_"),
				trial_name = nursery,
				plot_id = as.character(ent),
				location = b[1],
				planting_date = b[2],
				sowing = b[3],
				variety = trimws(r$Sel_Hist),
				variety_code = as.character(r$GID),
				variety_pedigree = trimws(r$Cross),
				disease_severity = as.character(round(r[[nm]], 2))
			)
		})
		do.call(rbind, parts)
	}

	d <- rbind(
		one(r1, "15HLBSN"),
		one(r2, "15HZAN"),
		one(r3, "41SAWSN"),
		one(r4, "56IBWSN")
	)

	# the local checks are not named; they have "LOCAL CHECK" instead of a pedigree
	chk <- d$variety_pedigree %in% "LOCAL CHECK"
	d$variety_pedigree[chk] <- NA_character_
	d$variety_traits <- ifelse(chk, "local check", NA_character_)

	stopifnot(all(d$location %in% sites$location))
	d <- merge(d, sites, by="location", all.x=TRUE)
	# the entries are identified by their GID; the unnamed local checks all share GID 304660
	d$treatment <- d$variety_code
	d$crop <- "wheat"
	d$disease <- "wheat blast"
	d$severity_scale <- "0-100%"
	d$stress <- "disease"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	# entries that were not scored in a trial have no other data
	d <- d[!is.na(d$disease_severity), ]
	d$record_id <- seq_len(nrow(d))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

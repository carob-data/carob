# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Replication Data for: MAMA SASHA Monitoring Data

The Mama SASHA project was set in Bungoma county in Kenya’s Western Province. The overall project goal was to improve the health status of pregnant women and the nutritional status of children up to two years through an integrated OFSP and health service-delivery strategy. Nurses dispensed vouchers for OFSP vines, which women could redeem for cuttings of the Kabode and Vita varieties.
"

	issues <- "
	The survey has no yields.
	The area of the plot is an estimate of the length and width by the community health worker.
"

	notes <- "
	Monthly home visits from 2011 to 2013 (form A2). One record for each visit to a plot that was planted with the vines from a voucher.
	hhid is the code of the woman who got the voucher. Codes ending in 999 or 00 mean unknown, and are NA.
	Planting and interview dates are NA if the plot was planted after the visit (481 records).
	A woman can have several records: a second visit to the same plot, or another plot. The data do not tell which.
	Each voucher was for 100 cuttings of Kabode and 100 cuttings of Vita (form A1), so both are in variety.
	crop_health is the class on the form, for maintenance, pests and diseases together: good, fair or poor.
	Records of plots that were not planted, and records without area, planting date and crop_health, were removed.
	The coordinates are for the district. The data have no coordinates.
	MISSING: yields, fertilizer use.
	NOT PROCESSED: vouchers (A1), repeated visits to the plots of about 14 vine multipliers (A3, A4), and kitchen gardens.
	NOT PROCESSED: knowledge, food frequency, and health worker and clinic records.
"

	uri <- "doi:10.21223/P3/CZKANF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP; UTORONTO; UW",
		publication = NA,
		project = "Mama SASHA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "doi:10.21223/P3/VSEUG6; doi:10.21223/P3/M3ZMKR",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "A2 - Monthly Home Visits.dta"]
	r <- unique(haven::read_dta(f))

	d <- data.frame(
		hhid = format(r$link_ANC_id, scientific=FALSE, trim=TRUE),
		plot_id = as.character(1:nrow(r)),
		country = "Kenya",
		adm1 = "Bungoma",
		adm2 = c("Bungoma North", "Bungoma East", "Kimilili", "Bunyala")[match(r$dis, 1:4)],
		location = carobiner::fix_name(as.character(r$namevill), "title"),
		crop = "sweetpotato",
		variety = "Kabode;Vita",
		flesh_color = "orange",
		landscape_position = c("upland", "lowland")[match(r$plt_type, 1:2)],
		crop_health = c("good", "fair", "poor")[match(r$observe, 2:4)]
	)
	d$hhid[!grepl("^[0-9]{11}$", d$hhid) | grepl("(999|00)$", d$hhid)] <- NA
	d$location[which(d$location == "" | grepl("Missing|^[0-9]+$", d$location))] <- NA
	d$adm1[which(d$adm2 == "Bunyala")] <- "Busia"

	# length and width in m, 9999 and 99999 are missing
	len <- as.numeric(r$ofsp_l)
	wid <- as.numeric(r$ofsp_w)
	d$field_size <- len * wid / 10000
	d$field_size[which(len == 0 | wid == 0 | len >= 999 | wid >= 999)] <- NA

	ym <- sprintf("%04d-%02d", as.integer(r$yearplant), as.integer(r$monthplant))
	date <- as.character(as.Date(paste0(ym, "-", as.integer(r$dayplant)), "%Y-%m-%d"))
	d$planting_date <- ifelse(is.na(date), ym, date)
	i <- as.integer(r$year2)
	date <- as.Date(paste(i, as.integer(r$monthome), as.integer(r$dayhome), sep="-"), "%Y-%m-%d")
	d$interview_date <- as.character(date)
	# not possible, one of the two is wrong
	i <- which(d$planting_date > d$interview_date)
	d$planting_date[i] <- NA
	d$interview_date[i] <- NA

	d <- d[which(r$observe != 1), ]
	d <- d[!(is.na(d$field_size) & is.na(d$planting_date) & is.na(d$crop_health)), ]

	geo <- data.frame(
		adm2 = c("Bungoma East", "Bungoma North", "Bunyala", "Kimilili"),
		latitude = c(0.6000, 0.7833, 0.1000, 0.7833),
		longitude = c(34.7333, 34.8833, 34.0333, 34.7167)
	)
	i <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_from_source <- FALSE
	d$geo_source <- ifelse(is.na(d$latitude), NA, "LLM memory")

	d$trial_id <- "Mama SASHA monitoring"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

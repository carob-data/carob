# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ae_zone: agro-ecological zone code (SZ, EZ, WLZ, ELZ).
# cuttings_per_ha: cassava cuttings per hectare (AvgCutph).
# cgm_severity: cassava green mite severity score (1-5 scale).
# cgm_incidence: cassava green mite incidence (%).
# tissue: plant organ assessed for disease in long table (leaf or root).


carob_script <- function(path) {

"
Cassava Yield Study, Certified seed vs recycled seed performance 2020

Evaluation of yield benefits of certified cassava seed.
"

issues <- "
	tRwt_kg, plot_size, and FRY do not reconcile (plot_size may not be harvested area; FRY used as yield).
	Age (0-30) has no stated unit and was omitted.
	Disease and mite scoring scales are not stated in the dictionary (values 2-4.74 severity, 0-100 incidence).
"

notes <- "
	On-farm cassava seed-class comparison in Tanzania, 2020 (~102 plots; empty CSV rows dropped).
	FarmCat dictionary labels used for seed_source (CTRL = control, CSE = cassava seed entrepreneur, QDSR = quality declared seed).
	FRY converted from t/ha to kg/ha; yield_marketable = (FRY - uMFRY_CBSD) * 1000 (>= 0); StpAcre / 0.4046863 -> stem_density; Avg_psh -> plant_height (cm).
	Region \"Shinyanya\" fixed to Shinyanga; \"Ruaha\" (Newala district) fixed to Mtwara; missing Bunda coordinates filled with Bunda centroid (-2.0500, 33.8667; geo_from_source = FALSE).
	plot_size values above 350 m2 kept as recorded.
	Missing: N/P/K fertilizer, irrigated, yield_moisture, and exact planting/harvest dates (year 2020 only) are not reported.
	Not processed: Age (unit unstated); tRwt_kg, Tnr, tSwt_kg, tNo_shoots (plot totals that do not reconcile with FRY/plot_size).
	Not processed: MaxSh_cm, AveExsh_cm, AvShtppt (alternative height/shoot summaries); CuttpAcre (AvgCutph kept); r2Inc, r3Inc (components of tCBSDinc); ID, FarmerID.
"

	uri <- "doi:10.25502/0f9j-vb11/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;seed_source",
		response_vars = "yield;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "best-cassava-yield-study-data-2020.csv"]
	r <- read.csv(f, na.strings=c("", "NA"), check.names=FALSE)
	r <- r[!is.na(r$Cultivar) & trimws(r$Cultivar) != "", ]

	num <- function(x) {
		x <- gsub(",", "", trimws(as.character(x)))
		x[x %in% c("", "NA")] <- NA
		as.numeric(x)
	}

	fry <- num(r$FRY)
	um <- num(r$uMFRY_CBSD)
	market <- (fry - um) * 1000
	market[market < 0] <- NA

	cls <- trimws(r$FarmCat)
	cls <- c(CTRL="control", CSE="cassava seed entrepreneur", QDSR="quality declared seed")[cls]

	adm1 <- trimws(r$Region)
	adm1[tolower(adm1) == "shinyanya"] <- "Shinyanga"
	adm1[tolower(adm1) == "ruaha"] <- "Mtwara"

	lat <- num(r$Lat)
	lon <- num(r$Long)
	gfs <- !is.na(lat) & !is.na(lon)
	miss <- is.na(lat) & trimws(r$District) == "Bunda"
	lat[miss] <- -2.0500
	lon[miss] <- 33.8667

	d <- data.frame(
		country = "Tanzania",
		adm1 = carobiner::fix_name(adm1, "title"),
		adm2 = carobiner::fix_name(trimws(r$District), "title"),
		location = carobiner::fix_name(trimws(r$Village), "title"),
		latitude = lat,
		longitude = lon,
		elevation = num(r$Altitude),
		trial_id = paste(trimws(r$Region), trimws(r$Village), "2020", sep="_"),
		planting_date = "2020",
		variety = trimws(r$Cultivar),
		seed_source = cls,
		treatment = paste(trimws(r$Cultivar), cls),
		ae_zone = trimws(r$AEZone),
		plot_area = num(r$plot_size),
		yield = fry * 1000,
		yield_marketable = market,
		plant_height = num(r$Avg_psh),
		stem_density = num(r$StpAcre) / 0.4046863,
		cuttings_per_ha = num(r$AvgCutph),
		cgm_severity = as.character(num(r$CGM_sev)),
		cgm_incidence = num(r$CGMinc),
		crop = "cassava",
		yield_part = "roots",
		yield_isfresh = TRUE,
		on_farm = TRUE,
		is_survey = FALSE,
		geo_from_source = gfs,
		record_id = seq_len(nrow(r))
	)
	# one trial per village, not per seed class
	d$trial_id <- as.character(as.integer(as.factor(paste(d$adm2, d$location, "2020"))))

	long <- rbind(
		data.frame(record_id=d$record_id, disease="cassava mosaic", disease_severity=as.character(num(r$CMD_sev)), disease_incidence=as.character(num(r$CMDinc)), tissue="leaf"),
		data.frame(record_id=d$record_id, disease="cassava brown streak", disease_severity=as.character(num(r$CBSDsev)), disease_incidence=as.character(num(r$LCBSDinc)), tissue="leaf"),
		data.frame(record_id=d$record_id, disease="cassava brown streak", disease_severity=as.character(num(r$rCBSDsev)), disease_incidence=as.character(num(r$tCBSDinc)), tissue="root")
	)
	long <- long[!(is.na(long$disease_severity) & is.na(long$disease_incidence)), ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}

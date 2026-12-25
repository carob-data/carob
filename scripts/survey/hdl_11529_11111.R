# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# herbicide_product: oxadiargyl (Topstar)

carob_script <- function(path) {

"Rice crop cuts conducted in Odisha (Mayurbhanj, Balasore, Keonjhar, Bhadrak, Khorda, Puri districts)"

issues <- "
	The codebook has grain weight in g for 2015 (1 m2), but the values are 0.24 to 0.89 and must be kg (2.4 to 8.9 t/ha).
	Urea is 0 for all 149 farms in 2013, and MoP is missing for 91 of these. Urea was probably not recorded in 2013; N_fertilizer is NA.
	Biomass of 94.9 and 392 kg in 5 m2 (201406044 and 201405035, one spot each) is impossible; set to NA. The others have 2 to 14.5 kg.
	FID 201605001 to 201605027 is used for two fields, with other coordinates, varieties and dates. These are probably different farmers.
	The second has _2 added to hhid.
	Direct seeded rice with a transplanting date (17 fields), and transplanted rice without one (13 fields); kept.
	201502029 and 201506055 have a transplanting date before, or 2 days after, the sowing date; kept, as it is not clear which is wrong.
	Coordinates have two decimals and are missing for 200 fields; these have the centroid of the district.
"

notes <- "
	One record per field; yield and biomass are the mean of up to three spots. The spots (rep) are in the long data.
	The farmer code is hhid and trial_id.
	Yield is the weight at harvest; yield_moisture is the moisture of the grain at harvest. Biomass is fresh (fwy_total).
	Fields in Balasore, Cuttack, Keonjhar and Khordha (51 records) were left out before, and the reported coordinates were
	replaced by the centroid of the district for all fields.
	The yield in 2015 was computed for g and not for kg (it was 1000 times too low).
	Two fields had latitude and longitude switched or a wrong longitude (79.02 in Puri); the latter has the centroid of the district.
	Fertilizer is kg/acre. For urea and MoP either the total (2013, 2015) or the three top dressings (2014) are given; these were added up.
	There are no data on fertilizer, seed rate and weeding for 2016.
	Dates that were corrected: day and month switched (201502021, 201502024, 201502038 and 201502054), wrong year (201606012,
	201506057, 201406095), and a sowing date after the harvest that was removed (201406069).
	If there is no sowing or harvest date, the year is used (the rice is harvested in November and December).
	NOT PROCESSED: amounts of herbicide (g or ml of product per acre; the concentration is not known).
"

	uri <- "hdl:11529/11111"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		project = "CSISA",
		publication = NA,
		data_organization = "CIMMYT;IRRI",
		data_type = "crop-cuts",
		design = NA,
		carob_contributor = "Effie Ochieng'",
		carob_date = "2023-09-25",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		response_vars = "yield;fwy_total",
		treatment_vars = "none"
	)

	f <- ff[basename(ff) == "CSISA_OD_RiceCropCut_AllYearRawDataFinal.csv"]
	r <- read.csv(f, na.strings=c("-", "", "NA"))

	d <- data.frame(
		record_id = 1:nrow(r),
		country = "India",
		adm1 = "Odisha",
		adm2 = r$District_Name,
		latitude = r$Latitude,
		longitude = r$Longitude,
		hhid = as.character(r$FID),
		on_farm = TRUE,
		is_survey = TRUE,
		crop_cut = TRUE,
		season = tolower(r$Season),
		crop = "rice",
		variety = trimws(r$VAR),
		planting_date = as.character(as.Date(r$DOS, "%d-%b-%y")),
		transplanting_date = as.character(as.Date(r$DOT, "%d-%b-%y")),
		harvest_date = as.character(as.Date(r$DOH, "%d-%b-%y")),
		# from kg/acre to kg/ha
		seed_rate = r$Seed_Rate * 2.4711,
		weeding_times = as.integer(r$H_Weed_No.),
		yield_part = "grain",
		yield_moisture = r$Gr_Moisture
	)
	d$hhid <- ifelse(duplicated(d$hhid), paste0(d$hhid, "_2"), d$hhid)
	d$trial_id <- d$hhid

	d$variety <- carobiner::replace_values(d$variety, c("swarna", "lalat", "KalaChampa"), c("Swarna", "Lalat", "Kalachampa"))

	d$planting_method <- c(ManualRandomTransplanting="transplanting", ManualLineTransplanting="transplanting",
		MechanicalTransplanting="transplanting", DirectSeededRice="direct seeding", ManualBroadcasting="broadcasting")[r$CEM]
	d$planting_implement <- c(ManualRandomTransplanting="manual", ManualLineTransplanting="manual",
		MechanicalTransplanting="transplanter", ManualBroadcasting="manual")[r$CEM]

	# dates with day and month switched
	d$planting_date[d$hhid == "201502021"] <- "2015-07-08"
	d$transplanting_date[d$hhid == "201502021"] <- "2015-08-05"
	d$planting_date[d$hhid == "201502024"] <- "2015-07-02"
	d$transplanting_date[d$hhid == "201502038"] <- "2015-08-06"
	d$transplanting_date[d$hhid == "201502054"] <- "2015-08-07"
	# wrong year
	d$transplanting_date[d$hhid == "201606012"] <- "2016-07-04"
	d$transplanting_date[d$hhid == "201506057"] <- "2015-08-02"
	d$planting_date[d$hhid == "201406095"] <- "2014-07-10"
	# sowing after harvest
	d$planting_date[d$hhid == "201406069"] <- NA
	i <- is.na(d$planting_date)
	d$planting_date[i] <- as.character(r$Year[i])
	i <- is.na(d$harvest_date)
	d$harvest_date[i] <- as.character(r$Year[i])

	# Fertilizer in kg/acre. If there is a total for urea and MoP, the top dressings are zero, and the other way around
	urea <- r$Urea_Total + r$Urea_1_Top + r$Urea_2_Top + r$Urea_3_Top
	urea[r$Year == 2013] <- NA
	mop <- r$MoP_Total + r$MoP_1_Top + r$MoP_2_Top + r$MoP_3_Top
	dap <- r$DAP_Total
	d$N_fertilizer <- (dap * 0.18 + urea * 0.46) * 2.4711
	d$P_fertilizer <- dap * 0.201 * 2.4711
	d$K_fertilizer <- mop * 0.498 * 2.4711
	d$fertilizer_amount <- (dap + urea + mop) * 2.4711
	type <- cbind(DAP=dap, KCl=mop, urea=urea) > 0
	d$fertilizer_type <- apply(type, 1, \(i) paste(colnames(type)[i %in% TRUE], collapse=";"))
	d$fertilizer_type[d$fertilizer_type == ""] <- "none"
	d$fertilizer_type[is.na(dap)] <- NA
	d$N_splits <- as.integer((dap > 0) + (r$Urea_1_Top > 0) + (r$Urea_2_Top > 0) + (r$Urea_3_Top > 0))
	d$N_splits[r$Year != 2014] <- NA

	pre <- c("None"="none", "Pendimethalin"="pendimethalin", "Pretilachlor"="pretilachlor",
		"Topstar"="oxadiargyl", "STAR GOLD"="unknown", "Superstar"="unknown")[r$Pre_Herbicide_Name]
	post <- c("None"="none", "2,4 D"="2,4-D", "Almix"="chlorimuron-ethyl;metsulfuron", "Bispyribac Sodiam"="bispyribac-sodium",
		"Almix + Bispyribac Sodiam"="chlorimuron-ethyl;metsulfuron;bispyribac-sodium", "Pyrozusulfuron"="pyrazosulfuron")[r$Post_Herbicide_Name]
	d$herbicide_product <- ifelse(pre == "none", post, ifelse(post == "none", pre, paste(pre, post, sep=";")))
	d$herbicide_used <- d$herbicide_product != "none"

	# from the weight in the sampled area to kg/ha. The area is 25, 5, 1 and 4 m2 in 2013 to 2016
	# The unit is kg, except for g for grain in 2016
	area <- c("2013"=25, "2014"=5, "2015"=1, "2016"=4)[as.character(r$Year)]
	kg <- ifelse(r$Year == 2016, 0.001, 1)
	dlong <- data.frame(
		record_id = d$record_id,
		rep = rep(1:3, each=nrow(r)),
		plot_area = area,
		yield = c(r$Yield_A, r$Yield_B, r$Yield_C) * kg * 10000 / area,
		fwy_total = c(r$TAGB_A, r$TAGB_B, r$TAGB_C) * 10000 / area
	)
	dlong$fwy_total[dlong$fwy_total > 100000] <- NA
	dlong <- dlong[!is.na(dlong$yield) | !is.na(dlong$fwy_total), ]
	dlong <- dlong[order(dlong$record_id, dlong$rep), ]
	d$plot_area <- area
	d$yield <- as.vector(tapply(dlong$yield, dlong$record_id, mean, na.rm=TRUE))
	d$fwy_total <- as.vector(tapply(dlong$fwy_total, dlong$record_id, mean, na.rm=TRUE))
	d$fwy_total[is.nan(d$fwy_total)] <- NA

	# coordinates: one record with switched latitude and longitude
	i <- which(d$latitude > 80)
	d[i, c("latitude", "longitude")] <- d[i, c("longitude", "latitude")]
	d$longitude[which(d$longitude < 80)] <- NA
	d$latitude[is.na(d$longitude)] <- NA
	d$geo_from_source <- !is.na(d$latitude)
	geo <- data.frame(
		adm2 = c("Bhadrak", "Mayurbhanj", "Puri"),
		lon = c(86.6167, 86.4059, 85.6984),
		lat = c(20.9786, 21.8907, 19.8658),
		geo_source = "GADM 4.1, adm2",
		geo_uncertainty = c(46171, 83588, 75939)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_source[d$geo_from_source] <- NA
	# two decimals
	d$geo_uncertainty[d$geo_from_source] <- 800
	i <- !d$geo_from_source
	d$longitude[i] <- d$lon[i]
	d$latitude[i] <- d$lat[i]
	d$lon <- d$lat <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

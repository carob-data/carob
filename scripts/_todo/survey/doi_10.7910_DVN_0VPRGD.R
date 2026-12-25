# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# submergence_damage: crop damage by submergence reported by the farmer (%)
# submergence_days: number of days that the crop was submerged
# drought_damage: crop damage by drought reported by the farmer (%)
# salinity_damage: crop damage by salinity reported by the farmer (%)

carob_script <- function(path) {

"
Rice Monitoring Survey: South Asia

Rice Monitoring Survey: South Asia (RMS-SA) Project was IRRI implemented with support from the Bill and Melinda Gates Foundation (BMGF) to monitor rice system that captures varietal turnovers over time. The project consisted of (a) household surveys of about 9,000 rice farmers in India, Bangladesh, and Nepal, (b) rice seeds collection from 20 % of the sample households, and (c) DNA fingerprinting of the sampled rice 
"

issues <- "
	India is only georeferenced by state. The districts, tahsils and villages are codes without names.
	The size of a bigha differs between districts in Bihar. The size in the code list (0.253 ha) was used for all.
	Katha in Bihar (707 plots) and Uttar Pradesh (104 plots) has no reliable size, so there is no field_size or yield.
	Boro planting year is taken as 2014; planting may have been in December 2013.
"

notes <- "
	Household survey in 2014 about rice in the 2013 kharif (India, Nepal) and aman season, and in the 2013-14 boro season (Bangladesh).
	The Nepal tables for crops, plots and varieties are also in doi:10.7910/DVN/VVGCH7; they are only used here.
	field_size is the plot area times the part of the plot used for the crop and variety. Yields were reported by farmers.
	The code list of the survey has 'Katha=0.2 ha', which would give rice yields below 1 t/ha in Nepal and West Bengal.
	Nepal: 1 bigha = 20 katha = 400 dhur = 0.677 ha, 1 ropani = 0.0509 ha (https://en.wikipedia.org/wiki/Nepalese_customary_units_of_measurement).
	West Bengal: 1 bigha = 20 katha = 33 decimal, as for Bangladesh in this survey (https://en.wikipedia.org/wiki/Katha_(unit)).
	Bihar and Uttar Pradesh: 1 bigha = 20 bisswa and 32 bisswa = 1 acre (code list of the survey).
	Nepal: 'Bisswa' (210 plots) is 1/20 bigha, as in the code list. Bihar and West Bengal: 'Bisswa' (259 plots) gives impossible yields, so field_size and yield are NA.
	Bihar: bigha in district 12 (52 plots) would give a median yield of 9.5 t/ha; it must be larger there, and field_size and yield are NA.
	Rice yields of 0, below 100 kg/ha and above 14 t/ha are NA (wrong weight or area unit).
	Repeated records of crops (70), households and plots were removed.
	Ages below 12 and household sizes above 30 are NA.
	seed_source and percentage_sold are by household and variety.
	Fields of other crops (1640 records) were removed because they have no harvest or other measurement.
	NOT PROCESSED: animals, assets, opinions on stress, demonstrations and mini kits, time and risk preferences, seed renewal, traits, threshing and drying.
"

	uri <- "doi:10.7910/DVN/0VPRGD"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "IRRI",
		publication = NA,
		project = "RMS-SA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "overlaps:doi_10.7910_DVN_VVGCH7",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "INDIA_2014_Crop_IN.xls"]
	f2 <- ff[basename(ff) == "INDIA_2014_PlotList_IN.xls"]
	f3 <- ff[basename(ff) == "INDIA_2014_Household_IN.xls"]
	f4 <- ff[basename(ff) == "INDIA_2014_VarietyList_IN.xls"]
	f5 <- ff[basename(ff) == "NEPAL_2014_Crop_NP.xls"]
	f6 <- ff[basename(ff) == "NEPAL_2014_PlotList_NP.xls"]
	f7 <- ff[basename(ff) == "NEPAL_2014_Household_NP.xls"]
	f8 <- ff[basename(ff) == "NEPAL_2014_VarietyList_NP.xls"]
	f9 <- ff[basename(ff) == "BANGLADESH_2014_Aman_rice_BD.xls"]
	f10 <- ff[basename(ff) == "BANGLADESH_2014_Boro_rice_BD.xls"]
	f11 <- ff[basename(ff) == "BANGLADESH_2014_PlotList_BD.xls"]
	f12 <- ff[basename(ff) == "BANGLADESH_2014_Household_BD.xls"]
	f13 <- ff[basename(ff) == "BANGLADESH_2014_VarietyList_BD.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Crop", guess_max=100000)
	r2 <- carobiner::read.excel(f2, sheet="PlotList", guess_max=100000)
	r3 <- carobiner::read.excel(f3, sheet="Household", guess_max=100000)
	r4 <- carobiner::read.excel(f4, sheet=1, guess_max=100000)
	r5 <- carobiner::read.excel(f5, sheet="Crop", guess_max=100000)
	r6 <- carobiner::read.excel(f6, sheet="PlotList", guess_max=100000)
	r7 <- carobiner::read.excel(f7, sheet="Household", guess_max=100000)
	r8 <- carobiner::read.excel(f8, sheet=1, guess_max=100000)
	r9 <- carobiner::read.excel(f9, sheet="Aman_rice", guess_max=100000)
	r10 <- carobiner::read.excel(f10, sheet="Boro_rice", guess_max=100000)
	r11 <- carobiner::read.excel(f11, sheet="Plot_list", guess_max=100000)
	r12 <- carobiner::read.excel(f12, sheet="Hosuehold", guess_max=100000)
	r13 <- carobiner::read.excel(f13, sheet=1, guess_max=100000)

	## household identifiers. India has state names in the household table and numbers in the other tables
	states <- c("Bihar", "Odisha", "Uttar Pradesh", "West Bengal")
	r1$state <- states[r1$State_ID]
	r2$state <- states[r2$State_ID]
	r4$state <- states[r4$State_ID]
	r1$hhid <- paste("India", r1$State_ID, r1$District_ID, r1$Tahsil_ID, r1$Village_ID, r1$Household_number, sep="-")
	r2$hhid <- paste("India", r2$State_ID, r2$District_ID, r2$Tahsil_ID, r2$Village_ID, r2$Household_number, sep="-")
	r3$hhid <- paste("India", as.integer(factor(r3$State_ID, levels=states)), r3$District_ID, r3$Tahsil_ID, r3$Village_ID, r3$Household_number, sep="-")
	r4$hhid <- paste("India", r4$State_ID, r4$District_ID, r4$Tahsil_ID, r4$Village_ID, r4$Household_number, sep="-")
	r5$hhid <- paste("Nepal", r5$Region_ID, r5$District_ID, r5$VDC_ID, r5$Household_ID, sep="-")
	r6$hhid <- paste("Nepal", r6$Region_ID, r6$District_ID, r6$VDC_ID, r6$Household_ID, sep="-")
	r7$hhid <- paste("Nepal", r7$Region_ID, r7$District_ID, r7$VDC_ID, r7$Household_ID, sep="-")
	r8$hhid <- paste("Nepal", r8$Region_ID, r8$District_ID, r8$VDC_ID, r8$Household_ID, sep="-")
	r9$hhid <- paste("Bangladesh", r9$Division_ID, r9$District_ID, r9$Thana_ID, r9$Village_ID, r9$Household_ID, sep="-")
	r10$hhid <- paste("Bangladesh", r10$Division_ID, r10$District_ID, r10$Thana_ID, r10$Village_ID, r10$Household_ID, sep="-")
	r11$hhid <- paste("Bangladesh", r11$Division_ID, r11$District_ID, r11$Thana_ID, r11$Village_ID, r11$Household_ID, sep="-")
	divisions <- c("Barisal", "Chittagong", "Dhaka", "Khulna", "Rajshahi", "Rangpur")
	r12$hhid <- paste("Bangladesh", as.integer(factor(r12$Division_ID, levels=divisions)), r12$District_ID, r12$Thana_ID, r12$Village_ID, r12$Household_ID, sep="-")
	r13$hhid <- paste("Bangladesh", r13$Division_ID, r13$District_ID, r13$Thana_ID, r13$Village_ID, r13$Household_ID, sep="-")

	## crops. The variables in the three countries and seasons are the same
	r1$country <- "India"
	r5$country <- "Nepal"
	r9$country <- r10$country <- "Bangladesh"
	r1$season <- r5$season <- "kharif"
	r9$season <- "aman"
	r10$season <- "boro"
	r1$geo_key <- r1$state
	r5$geo_key <- as.character(r5$District_ID)
	r9$geo_key <- r9$thana_name
	r10$geo_key <- r10$thana_name
	r1$crop_number <- r1$Crop_2013
	r5$crop_number <- r5$Crop_2013
	r9$crop_number <- r9$Crop_Aman
	r10$crop_number <- r10$Crop_Boro
	r10$area_ha <- NULL
	r9$area_ha <- NULL
	# the variables in the boro table start with "a"
	names(r10) <- gsub("^a(b?)(crop_which|prop_plot_area|variety_name_rice|not_coded|method_planting|unit_prod|proct_total|irrigation_source|was_submerged|days_total|prop_damage|salinity_dam|salinity_damage|drogh_kha|prot_dam)$", "\\2", names(r10))
	v <- c("country", "season", "geo_key", "hhid", "Plot_ID", "crop_number", "crop_which", "prop_plot_area", "variety_name_rice", "not_coded", "method_planting", "unit_prod", "proct_total",
		"was_submerged", "days_total", "prop_damage", "salinity_dam", "salinity_damage", "drogh_kha", "prot_dam")
	r1$village <- r5$village <- NA
	r1$irrigation_source <- r5$irrigation_source <- NA
	x <- rbind(r1[, c(v, "village", "irrigation_source")], r5[, c(v, "village", "irrigation_source")], r9[, c(v, "village", "irrigation_source")], r10[, c(v, "village", "irrigation_source")])
	x <- x[!duplicated(x[, c("country", "season", "hhid", "Plot_ID", "crop_number")]), ]

	# the harvest was only recorded for rice
	x <- x[x$crop_which %in% "Rice", ]
	weights <- data.frame(
		unit_prod = c("kgs", "40 kg bag", "40 kg bag (1 mann)", "40 kg bag (Mann)", "50 kg bag", "60 kg bag", "60 kg bag (1 Muri)", "75 kg bag", "80 kg bag", "100 kg bag", "Gon (170.66 Kg)", "Mani (10.6kg)"),
		unit_kg = c(1, 40, 40, 40, 50, 60, 60, 75, 80, 100, 170.66, 10.6)
	)
	x <- merge(x, weights, by="unit_prod", all.x=TRUE)

	d <- data.frame(
		country = x$country,
		geo_key = x$geo_key,
		location = trimws(x$village),
		hhid = x$hhid,
		field_id = as.character(x$Plot_ID),
		season = x$season,
		planting_date = ifelse(x$season == "boro", "2014", "2013"),
		crop = "rice",
		yield_part = "grain",
		variety_label = x$variety_name_rice,
		variety = trimws(ifelse(x$variety_name_rice %in% c("Others", "Other (specify)", "Other Hybrid", "Other Improved") & !is.na(x$not_coded), x$not_coded, x$variety_name_rice)),
		part = ifelse(x$prop_plot_area > 0 & x$prop_plot_area <= 1, x$prop_plot_area, NA),
		production = x$proct_total * x$unit_kg,
		submergence = x$was_submerged == "Yes",
		submergence_damage = x$prop_damage,
		submergence_days = x$days_total,
		drought = x$drogh_kha == "Yes",
		drought_damage = x$prot_dam,
		stress = ifelse(x$salinity_dam == "Yes", "soil salinity", NA),
		salinity_damage = x$salinity_damage,
		method = x$method_planting,
		season_source = x$irrigation_source
	)
	d$variety_type <- ifelse(d$variety_label %in% c("Other Hybrid", "Hybrid", "Arize 644"), "hybrid", ifelse(d$variety_label %in% "Other Improved", "improved",
		ifelse(tolower(d$variety_label) %in% "other traditional", "traditional", NA)))
	d$variety[d$variety %in% c("Unknown/ don't know", "Dont know", "Others", "Other (specify)", "Other Hybrid", "Other Improved", "Other traditional", "Other Traditional", "Hybrid", "")] <- NA
	d$variety <- gsub("^([a-z])", "\\U\\1", d$variety, perl=TRUE)
	d$planting_method <- c("Transplanting"="transplanting", "Broadcasting"="broadcasting", "Direct (line) seeding"="line sowing")[d$method]

	## plots
	r2$area <- r2$state
	r6$area <- "Nepal"
	r11$area <- "Bangladesh"
	v <- c("area", "hhid", "Plot_ID", "unit_plot", "plot_size", "tenure", "land_type")
	r11$irrigation_source <- NA
	plots <- rbind(r2[, c(v, "irrigation_source")], r6[, c(v, "irrigation_source")], r11[, c(v, "irrigation_source")])
	plots <- plots[!duplicated(plots[, c("hhid", "Plot_ID")]), ]
	plots$unit <- tolower(gsub(" .*", "", plots$unit_plot))

	units <- rbind(
		expand.grid(unit = c("acre", "decimal", "ha"), area = c(states, "Nepal", "Bangladesh"), stringsAsFactors=FALSE),
		data.frame(
			unit = c("bigha", "bigha", "bisswa", "bigha", "katha", "bigha", "bisswa", "katha", "dhur", "ropani", "bigha"),
			area = c("Bihar", "Uttar Pradesh", "Uttar Pradesh", "West Bengal", "West Bengal", "Nepal", "Nepal", "Nepal", "Nepal", "Nepal", "Bangladesh")
		)
	)
	units$unit_ha <- c(rep(c(1/2.471, 1/247.1, 1), 6),
		20/(32*2.471), 20/(32*2.471), 1/(32*2.471), 33/247.1, 33/247.1/20, 0.67726, 0.67726/20, 0.67726/20, 0.67726/400, 0.050872, 33/247.1)
	# the bigha is much larger in district 12 of Bihar, with a median rice yield of 9.5 t/ha
	plots$unit[grepl("^India-1-12-", plots$hhid) & plots$unit == "bigha"] <- "unknown"
	plots <- merge(plots, units, by=c("area", "unit"), all.x=TRUE)
	plots <- data.frame(
		hhid = plots$hhid,
		field_id = as.character(plots$Plot_ID),
		plot_ha = plots$plot_size * plots$unit_ha,
		land_type = gsub(" land", "", tolower(plots$land_type)),
		land_tenure = tolower(plots$tenure),
		plot_source = plots$irrigation_source
	)
	tenure <- c("own"="owned", "rented-in fixed rate"="rented-in", "rented-in sharecropping"="sharecrop", "rented-out fixed rate"="rented-out", "rented-out sharecropping"="sharecropped-out", "public land"="public land", "other (specify)"="other")
	plots$land_tenure <- tenure[plots$land_tenure]
	d <- merge(d, plots, by=c("hhid", "field_id"), all.x=TRUE)
	d$field_size <- d$plot_ha * d$part
	d$field_size[d$field_size > 20] <- NA
	d$yield <- d$production / d$field_size
	d$yield[d$yield < 100 | d$yield > 14000] <- NA
	d$yield_isfresh <- TRUE

	irrigation <- data.frame(
		source = c("no irrigation (rainfed)", "Deisel Shallow Tube Well", "Diesel Deep Tube Well", "Electric Deep Tube Well", "Electric Sallow Tube Well", "Canal", "Pond/River", "Lift Irrigation", "Others", "Other"),
		irrigation_source = c("none", "groundwater", "groundwater", "groundwater", "groundwater", "canal", "surface water", "surface water", "unknown", "unknown"),
		irrigation_lifting = c(NA, "diesel pump", "diesel pump", "electric pump", "electric pump", NA, NA, "motorized pump", NA, NA)
	)
	d$source <- ifelse(d$country == "Bangladesh", d$season_source, d$plot_source)
	d <- merge(d, irrigation, by="source", all.x=TRUE)
	d$irrigated <- d$irrigation_source != "none"

	## seed source and use of the harvest by household and variety
	r4$season <- r8$season <- "kharif"
	r13$season <- tolower(r13$season)
	v <- c("hhid", "season", "variety_name_rice2", "not_coded2", "replenish_source", "total_kgs", "sold_kgs")
	seed <- rbind(r4[, v], r8[, v], r13[, v])
	seed$variety <- trimws(ifelse(seed$variety_name_rice2 %in% c("Others", "Other (specify)", "Other Hybrid", "Other Improved") & !is.na(seed$not_coded2), seed$not_coded2, seed$variety_name_rice2))
	seed$variety <- gsub("^([a-z])", "\\U\\1", seed$variety, perl=TRUE)
	seed$seed_source <- tolower(gsub(" \\(specify\\)", "", seed$replenish_source))
	seed$percentage_sold <- ifelse(seed$total_kgs > 0 & seed$sold_kgs <= seed$total_kgs, 100 * seed$sold_kgs / seed$total_kgs, NA)
	seed <- seed[!is.na(seed$variety) & !duplicated(seed[, c("hhid", "season", "variety")]), ]
	d <- merge(d, seed[, c("hhid", "season", "variety", "seed_source", "percentage_sold")], by=c("hhid", "season", "variety"), all.x=TRUE)

	## households
	r3$area <- r3$State_ID
	r7$area <- "Nepal"
	r12$area <- "Bangladesh"
	r3$village_name <- r12$village_name <- NA
	v <- c("area", "hhid", "village_name", "starting_time", "sex", "age", "Edu", "religion", "adults", "children", "own_toland", "land_un", "electricity")
	hh <- rbind(r3[, v], r7[, v], r12[, v])
	hh <- hh[!duplicated(hh$hhid), ]
	hh$unit <- tolower(gsub(" .*", "", hh$land_un))
	hh <- merge(hh, units, by=c("area", "unit"), all.x=TRUE)
	hh <- data.frame(
		hhid = hh$hhid,
		village = trimws(hh$village_name),
		interview_date = as.character(as.Date(substr(hh$starting_time, 1, 10), "%d/%m/%Y")),
		sex = tolower(hh$sex),
		age = ifelse(hh$age < 12, NA, hh$age),
		education_years = as.integer(gsub("No schooling", 0, gsub("(Class|Grade) ([0-9]*).*", "\\2", ifelse(grepl("Class|Grade|No", hh$Edu), hh$Edu, NA)))),
		religion = tolower(hh$religion),
		hh_size = hh$adults + hh$children,
		farmland_owned = hh$own_toland * hh$unit_ha,
		electricity = hh$electricity == "Yes"
	)
	hh$hh_size[hh$hh_size > 30 | hh$hh_size == 0] <- NA
	hh$farmland_owned[hh$farmland_owned > 100] <- NA
	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$location <- ifelse(is.na(d$location), d$village, d$location)

	dgeo <- data.frame(
		country = c(rep("India", 4), rep("Nepal", 10), rep("Bangladesh", 75)),
		geo_key = c(
			"Bihar", "Odisha", "Uttar Pradesh", "West Bengal",
			"4", "15", "16", "17", "33", "34", "49", "56", "57", "71",
			"Amtali", "Bamna", "Betagi", "Patharghata", "Agailjhara", "Babuganj", "Barisal",
			"Gournadi", "Hizla", "Muladi", "Bhola", "Burhanuddin", "Charfasson", "Lalmohan",
			"Monpura", "Tazumuddin", "Dhunat", "Dubchachia", "Kahalu", "Nandigram", "Shariakandi",
			"Faridganj", "Haimchar", "Chandanaish", "Hathazari", "Mirsharai", "Patiya", "Rangunia",
			"Sandwip", "Satkania", "Sitakunda", "Kathalia", "Nalchity", "Rajapur", "Jhenaidah",
			"Kaliganj (Jhenaidaha)", "Kotchandpur", "Moheshpur", "Bhurungamari", "Chilmari",
			"Nageswari", "Razibpur", "Rowmari", "Daulatpur (Manikganj)", "Ghior", "Harirampur",
			"Manikganj", "Singair", "Bagatipara", "Baraigram", "Gurudaspur", "Lalpur", "Bhandaria",
			"Nazirpur", "Nesarabad", "Bagmara", "Charghat", "Durgapur (Rajshahi)", "Godagari",
			"Puthia", "Rajshahi Metro", "Assasuni", "Debhata", "Satkhira", "Shyamnagar", "Tala",
			"Bhedarganj", "Goshairhat", "Naria", "Shariatpur", "Baliadangi", "Haripur",
			"Pirganj (Thakurgaon)", "Ranisonkail", "Thakurgaon"
		),
		adm1 = c(
			"Bihar", "Odisha", "Uttar Pradesh", "West Bengal",
			"East", "East", "East", "Central", "Central", "Central", "West", "Mid-Western", "Mid-Western", "Far-Western",
			rep("Barisal", 16), rep("Rajshahi", 5), rep("Chittagong", 10), rep("Barisal", 3),
			rep("Khulna", 4), rep("Rangpur", 5), rep("Dhaka", 5), rep("Rajshahi", 4),
			rep("Barisal", 3), rep("Rajshahi", 6), rep("Khulna", 5), rep("Dhaka", 4), rep("Rangpur", 5)
		),
		adm2 = c(
			rep(NA_character_, 4),
			"Mechi", "Sagarmatha", "Sagarmatha", "Janakpur", "Narayani", "Narayani", "Lumbini", "Rapti", "Bheri", "Seti",
			rep("Barguna", 4), rep("Barisal", 6), rep("Bhola", 6), rep("Bogra", 5), rep("Chandpur", 2),
			rep("Chittagong", 8), rep("Jhalokati", 3), rep("Jhenaidah", 4), rep("Kurigram", 5),
			rep("Manikganj", 5), rep("Natore", 4), rep("Pirojpur", 3), rep("Rajshahi", 6),
			rep("Satkhira", 5), rep("Shariatpur", 4), rep("Thakurgaon", 5)
		),
		adm3 = c(
			rep(NA_character_, 4),
			"Jhapa", "Saptari", "Siraha", "Dhanusa", "Bara", "Parsa", "Rupandehi", "Dang", "Banke", "Kailali",
			"Amtali", "Bamna", "Betagi", "Patharghata", "Agailjhara", "Babuganj", "Barisal Sadar (Kotwali)",
			"Gaurnadi", "Hizla", "Muladi", "Bhola Sadar", "Burhanuddin", "Char Fasson", "Lalmohan",
			"Manpura", "Tazumuddin", "Dhunat", "Dhupchanchia", "Kahaloo", "Nandigram", "Sariakandi",
			"Faridganj", "Haim Char", "Chandanaish", "Hathazari", "Mirsharai", "Patiya", "Rangunia",
			"Sandwip", "Satkania", "Sitakunda", "Kanthalia", "Nalchity", "Rajapur", "Jhenaidah Sadar",
			"Kaliganj", "Kotchandpur", "Maheshpur", "Bhurungamari", "Chilmari",
			"Nageshwari", "Char Rajibpur", "Raumari", "Daulatpur", "Ghior", "Harirampur",
			"Manikganj Sadar", "Singair", "Bagati Para", "Baraigram", "Gurudaspur", "Lalpur", "Bhandaria",
			"Nazirpur", "Nesarabad (Swarupkati)", "Baghmara", "Charghat", "Durgapur", "Godagari",
			"Puthia", "Boalia", "Assasuni", "Debhata", "Satkhira Sadar", "Shyamnagar", "Tala",
			"Bhedarganj", "Gosairhat", "Naria", "Shariatpur Sadar", "Baliadangi", "Haripur",
			"Pirganj", "Ranisankail", "Thakurgaon Sadar"
		),
		latitude = c(
			25.9035, 20.1832, 27.1428, 24.4160,
			26.5830, 26.6069, 26.7416, 26.8510, 27.1069, 27.2232, 27.5488, 27.9660, 28.0956, 28.7312,
			22.0616, 22.2764, 22.3482, 22.0858, 22.9735, 22.8339, 22.7238,
			22.9777, 22.9550, 22.9246, 22.6712, 22.4792, 22.1306, 22.3108,
			22.2118, 22.4047, 24.6713, 24.8847, 24.8265, 24.6881, 24.8935,
			23.1387, 23.0611, 22.2223, 22.5188, 22.8211, 22.2892, 22.4619,
			22.5018, 22.1092, 22.5333, 22.4243, 22.5953, 22.5557, 23.5146,
			23.3713, 23.4568, 23.3189, 26.1306, 25.5567,
			25.9589, 25.4472, 25.5800, 23.9640, 23.8633, 23.7176,
			23.8167, 23.7879, 24.3048, 24.2576, 24.3732, 24.1966, 22.4580,
			22.7702, 22.7318, 24.5942, 24.2983, 24.4565, 24.4840,
			24.4268, 24.3781, 22.4992, 22.5940, 22.7084, 22.2026, 22.7289,
			23.2696, 23.0843, 23.3122, 23.2158, 26.0968, 25.8873,
			25.8213, 25.9330, 26.0546
		),
		longitude = c(
			86.1184, 84.4491, 80.7725, 88.0500,
			87.8877, 86.7520, 86.3514, 86.0381, 85.0716, 84.8288, 83.4058, 82.4807, 81.7748, 80.9061,
			90.1519, 90.0557, 90.1413, 89.9638, 90.1306, 90.3123, 90.3707,
			90.2090, 90.5178, 90.3896, 90.6519, 90.7497, 90.7176, 90.7622,
			90.9651, 90.8139, 89.5189, 89.1325, 89.2478, 89.2258, 89.5997,
			90.7622, 90.6607, 92.0706, 91.8018, 91.5350, 91.9446, 92.0552,
			91.4826, 92.0807, 91.7109, 90.0936, 90.2811, 90.1262, 89.1425,
			89.1490, 89.0027, 88.8567, 89.6834, 89.7093,
			89.7359, 89.7681, 89.8318, 89.7730, 89.9280, 89.9469,
			90.0169, 90.1498, 88.9585, 89.1661, 89.1832, 88.9921, 90.0211,
			89.9721, 90.1006, 88.8127, 88.7928, 88.7650, 88.4073,
			88.8486, 88.6211, 89.2055, 88.9935, 89.0454, 89.1468, 89.2269,
			90.5273, 90.4330, 90.4410, 90.3156, 88.2526, 88.1513,
			88.3242, 88.2628, 88.4652
		),
		geo_uncertainty = c(
			305000, 410000, 523000, 361000,
			38900, 33300, 29600, 38400, 34900, 30200, 33200, 46000, 49300, 52800,
			31900, 9800, 18400, 19300, 12400, 13100, 18400,
			18600, 19800, 16300, 20300, 13500, 21100, 15400,
			20200, 25600, 19900, 12400, 14800, 16900, 21900,
			15700, 10200, 13500, 15800, 21100, 18900, 20600,
			25100, 14400, 20400, 13700, 14900, 11900, 20700,
			16500, 13100, 21400, 16300, 15000,
			19600, 10600, 16000, 19800, 10600, 13400,
			16200, 13900, 10700, 16400, 15800, 16700, 15600,
			14000, 12700, 18400, 10700, 12600, 19800,
			13100, 4000, 19100, 14300, 18800, 31300, 16100,
			16400, 16100, 13600, 12600, 16600, 15300,
			25100, 16400, 24600
		)
	)
	d <- merge(d, dgeo, by=c("country", "geo_key"), all.x=TRUE)
	d$geo_source <- "GADM"
	d$geo_from_source <- FALSE

	d$survey_year <- 2014L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d <- d[, setdiff(names(d), c("geo_key", "variety_label", "part", "production", "method", "season_source", "plot_source", "plot_ha", "source", "village"))]
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

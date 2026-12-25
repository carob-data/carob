# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, medium slope, steep slope)
# soil_depth_class (character): soil depth as a class (shallow, medium, deep)
# soil_conservation (character): soil and water conservation practice used in the field

carob_script <- function(path) {

"
Baseline data for the CSAT project-Mali

The West African Sahel and dry savannahs cover a large northern sector of the sub-region from Nigeria through Benin, Niger, Burkina Faso, Mali, to Senegal where natural resource limitations, especially water scarcity and land degradation, are expected to be exacerbated by climate change. The main goal of the proposed project is to introduce climate smart agricultural technologies and innovations in the Sahel and dry savannah regions of Mali and Niger that will improve rural livelihoods and food security. In the first of the two components of the project, we will use innovation platforms (IPs) to scale out exisitng technologies along the value  chain of key commodities. In Niger the delivery mechanisms that the current Norwegian project (RED/SAACC-Niger) is applying will also be adopted. In the second project component  we  will conduct research  to develop and adapt additional technological options to expand the pool from which farmers and other value chain actors get to choose from.
"

	issues <- "
	Areas of plots and fields are only recorded in whole hectares; per-ha values of small plots are not precise.
	The unit of some fertilizer amounts is not clear (kg or bags); they are NA for 539 plots.
	The formula of the compound (NPK) fertilizer is not given; N, P and K are NA if it was used.
	pests_and_diseases_m.csv and climate_smart_training_m.csv can not be downloaded.
	Regions and cercles are numeric codes; their names were derived from the GPS points.
"

	notes <- "
	One record for each plot in the last season (July 2018 to June 2019); interviews were in July 2019 to February 2020.
	Yield is the dry harvest divided by the plot area. For intercrops it is the harvest of the main crop.
	The 'fresh or green' harvest is only used for vegetables, roots and tubers without a dry harvest.
	Zero harvests are NA. Yields below 10 kg/ha are NA.
	Yields above 10,000 (maize, rice), 5,000 (other grain and seed) and 100,000 kg/ha (others) are NA.
	Plots with a size of 0 have no per-ha values.
	The price shows that some fertilizer amounts are in bags (more than 5,000 CFA per unit); 50 kg per bag was used.
	Other fertilizer amounts below 10 kg/ha are NA because they are probably also bags.
	Manure amounts below 50 kg/ha (probably carts) and of 9999 are NA. Seed amounts of 999 are NA.
	65 plots with an unnamed 'other' crop were removed.
	Sheep and rams were added up, as were the two records for donkeys. Household size of 0 or 99 is men plus women.
	Households without a usable GPS point have the median of the village, or else of the commune or cercle.
	529 plots have no record in the table with fields; soil and irrigation are NA.
	NOT PROCESSED: use of the harvest, markets, assets, food security, spending, shocks, migration, training, storage.
	NOT PROCESSED: rodent, soil fertility, input and labor constraints, wages, cost of labor and traction.
	MISSING: names of villages, communes and varieties, planting and harvest dates.
"

	uri <- "doi:10.25502/d4eh-s362/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, ignore=c("pests_and_diseases_m.csv", "climate_smart_training_m.csv"))

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "CSAT",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "plot.csv"]
	f2 <- ff[basename(ff) == "field_m.csv"]
	f3 <- ff[basename(ff) == "general_details_m.csv"]
	f4 <- ff[basename(ff) == "livestock_assets_m.csv"]

	r1 <- utils::read.csv(f1, na.strings=c("", "NA"), fileEncoding="latin1")
	r2 <- utils::read.csv(f2, na.strings=c("", "NA"), fileEncoding="latin1")
	r3 <- utils::read.csv(f3, na.strings=c("", "NA"), fileEncoding="latin1")
	r4 <- utils::read.csv(f4, na.strings=c("", "NA"), fileEncoding="latin1")

	yesno <- c(Yes=TRUE, No=FALSE)

	## GPS points are in many formats; use the first two numbers with decimals.
	## In the area of the survey latitude (10 to 16) is always larger than the longitude (4 to 12 W)
	gps <- gsub("([0-9]),([0-9]{6,})", "\\1.\\2", gsub("[.] +", ".", r3$homeGPS))
	pattern <- "^[^0-9]*([0-9]+[.][0-9]+)[^0-9]+([0-9]+[.][0-9]+)([^0-9]+([0-9]+).*|[^0-9]*)$"
	gps[!grepl(pattern, gps)] <- NA
	gps1 <- as.numeric(sub(pattern, "\\1", gps))
	gps2 <- as.numeric(sub(pattern, "\\2", gps))

	hh <- data.frame(
		hhid = as.character(r3$HOUSEHOLD),
		country = "Mali",
		adm1 = c("Koulikoro", "Sikasso", "Ségou", "Kayes")[r3$REGION],
		adm2 = c("101"="Koulikoro", "102"="Banamba", "201"="Kadiolo", "202"="Sikasso", "301"="Bla", "302"="Ségou",
			"303"="Barouéli", "401"="Yélimané", "402"="Nioro", "403"="Diéma")[as.character(r3$CERCLE)],
		location = paste("village", r3$VILLAGE),
		commune = r3$COMMUNE,
		latitude = pmax(gps1, gps2),
		longitude = -pmin(gps1, gps2),
		elevation = as.numeric(sub(pattern, "\\4", gps)),
		geo_from_source = TRUE,
		geo_source = "GPS",
		interview_date = as.character(as.Date(r3$startTime, "%d/%m/%Y")),
		is_head = yesno[r3$respHHhead],
		sex = tolower(r3$hhHead_gnder),
		age = r3$hhHead_age,
		civil_status = tolower(r3$hhHead_mstatus),
		education = c("None"="none", "Alphabétisation"="literacy course", "Koranic Studies / Franco-Arab / Medersa"="koranic",
			"Primary level"="primary", "Secondary studies"="secondary", "Formation professionnelle"="vocational", "Higher studies"="higher")[r3$eduLvl],
		education_years = r3$numYrs_educ,
		farming_experience = r3$farmExp_yrs,
		occupation = tolower(r3$hhHead_Occptn),
		hh_size = r3$hhSize,
		farmland = r3$totFarmSize,
		cropland_used = r3$numCultvtdLnd,
		credit_access = yesno[r3$accesCrdt],
		irrigation_source = c("channel"="canal", "drilling"="groundwater", "traditional well"="groundwater", "well with large diameter"="groundwater",
			"river"="river", "small retaining dam"="small reservoir", "other to be specified"="unknown")[r3$irrigtnSource],
		irrigation_method = c("drip irrigation"="drip", "gravity irrigation"="surface", "manual watering"="manual",
			"sprinkler irrigation"="sprinkler", "other to specify"="unknown")[r3$irrigatnMethd]
	)
	hh$survey_year <- 2019L
	## not possible; the clock was wrong
	hh$interview_date[substr(hh$interview_date, 1, 4) == "2017"] <- NA
	hh$civil_status[hh$civil_status == "do not know"] <- NA
	hh$occupation[hh$occupation == "other (specify)"] <- "other"
	hh$occupation[hh$occupation == "unemployed (none)"] <- "none"
	hh$education_years[hh$education %in% "none"] <- 0
	hh$age[hh$age == 99] <- NA
	hh$farming_experience[hh$farming_experience > 80] <- NA

	i <- hh$hh_size %in% c(0, 99)
	hh$hh_size[i] <- (r3$numhhMale + r3$numhhFemale)[i]
	hh$hh_size[hh$hh_size == 0] <- NA

	hh$elevation[hh$elevation < 100 | hh$elevation > 700] <- NA
	bad <- is.na(hh$latitude) | hh$latitude < 10 | hh$latitude > 16 | hh$longitude > -4 | hh$longitude < -12.5
	hh$latitude[bad] <- NA
	hh$longitude[bad] <- NA
	village <- aggregate(hh[c("latitude", "longitude")], hh["location"], median, na.rm=TRUE)
	commune <- aggregate(hh[c("latitude", "longitude")], hh["commune"], median, na.rm=TRUE)
	cercle <- aggregate(hh[c("latitude", "longitude")], hh["adm2"], median, na.rm=TRUE)
	i <- match(hh$location, village$location)[bad]
	hh$latitude[bad] <- village$latitude[i]
	hh$longitude[bad] <- village$longitude[i]
	hh$geo_source[bad] <- "median of the village"
	bad2 <- is.na(hh$latitude)
	i <- match(hh$commune, commune$commune)[bad2]
	hh$latitude[bad2] <- commune$latitude[i]
	hh$longitude[bad2] <- commune$longitude[i]
	hh$geo_source[bad2] <- "median of the commune"
	bad3 <- is.na(hh$latitude)
	i <- match(hh$adm2, cercle$adm2)[bad3]
	hh$latitude[bad3] <- cercle$latitude[i]
	hh$longitude[bad3] <- cercle$longitude[i]
	hh$geo_source[bad3] <- "median of the cercle"
	hh$geo_from_source[bad] <- FALSE
	hh$geo_uncertainty <- NA
	hh$geo_uncertainty[bad] <- 5000
	hh$geo_uncertainty[bad2] <- 20000
	hh$geo_uncertainty[bad3] <- 50000
	hh$commune <- NULL

	fld <- data.frame(
		hhid = as.character(r2$HOUSEHOLD),
		field_id = as.character(r2$FieldID),
		land_tenure = tolower(r2$ownrship),
		soil_quality = tolower(r2$soilFert),
		slope_class = c("Gentle slope (flat)"="flat", "Medium slope"="medium slope", "Steep slope"="steep slope")[r2$slope],
		soil_depth_class = tolower(r2$soilDepth),
		soil_color = tolower(r2$soilColor),
		soil_conservation = tolower(r2$conservatnMethd),
		irrigated = yesno[r2$useIrrigatn]
	)
	fld$soil_color[fld$soil_color == "other, specify"] <- NA
	fld$soil_conservation[fld$soil_conservation == "other, specify"] <- "other"

	## fertilizer in kg. A price above 5000 CFA is for a 50 kg bag (a kg costs about 240 CFA)
	npk <- r1$plot1_qtyNPK * ifelse(r1$plot1_NPKprice %in% 5001:100000, 50, 1)
	urea <- r1$plot1_qtyUrea * ifelse(r1$plot1_UreaPrice %in% 5001:100000, 50, 1)
	dap <- r1$plot1_qtyDAP * ifelse(r1$plot1_DAPprice %in% 5001:100000, 50, 1)

	size <- r1$Plot1_size * ifelse(r1$plot1_szUnit == "Acre", 0.4046863, 1)
	size[size == 0] <- NA
	npk <- npk / size
	urea <- urea / size
	dap <- dap / size
	npk[(npk > 0 & npk < 10) | npk > 1000] <- NA
	urea[(urea > 0 & urea < 10) | urea > 1000] <- NA
	dap[(dap > 0 & dap < 10) | dap > 1000] <- NA

	crops <- c(millet="pearl millet", maize="maize", sorghum="sorghum", groundnut="groundnut", cowpea="cowpea", rice="rice", sesame="sesame",
		vegetables="vegetable", "sweet potato"="sweetpotato", yam="yam", soybean="soybean", "irish potato"="potato", cassava="cassava")

	d <- data.frame(
		hhid = as.character(r1$HOUSEHOLD),
		field_id = as.character(r1$FieldID),
		plot_id = paste(r1$FieldID, r1$PlotID, sep="-"),
		planting_date = "2018",
		crop = crops[tolower(r1$plot1_cropCultvtd)],
		field_size = size,
		dry = r1$plot1_dryHrvst,
		fresh = r1$plot1_freshHrvst,
		intercropped = yesno[r1$plot1_intcrop],
		## the numbers are the codes in the names of the variables
		intercrops = paste0(
			ifelse(is.na(r1$plot1_InterCrops1), "", "maize;"),
			ifelse(is.na(r1$plot1_InterCrops2), "", "cowpea;"),
			ifelse(is.na(r1$plot1_InterCrops3), "", "pearl millet;"),
			ifelse(is.na(r1$plot1_InterCrops4), "", "groundnut;"),
			ifelse(is.na(r1$plot1_InterCrops5) & is.na(r1$plot1_InterCrops9), "", "sorghum;"),
			ifelse(is.na(r1$plot1_InterCrops6), "", "soybean;"),
			ifelse(is.na(r1$plot1_InterCrops7), "", "rice;"),
			ifelse(is.na(r1$plot1_InterCrops8), "", "sweetpotato;"),
			ifelse(is.na(r1$plot1_InterCrops10), "", "potato;"),
			ifelse(is.na(r1$plot1_InterCrops11), "", "sesame;"),
			ifelse(is.na(r1$plot1_InterCrops12), "", "yam;"),
			ifelse(is.na(r1$plot1_InterCrops13), "", "cassava;"),
			ifelse(is.na(r1$plot1_InterCrops14), "", "vegetable;")),
		intercrop_fraction = 1 - r1$plot1_prcntMnCrop / 100,
		variety_type = paste0(ifelse(is.na(r1$plot1_variety0), "", "local;"), ifelse(is.na(r1$plot1_variety1), "", "improved;")),
		residue_prevcrop_used = yesno[r1$plot1_cropResdue],
		planting_method = ifelse(r1$plot1_rowPlantn == "Yes", "line sowing", NA),
		seed_rate = ifelse(r1$plot1_qtySeedUsd %in% c(0, 999), NA, r1$plot1_qtySeedUsd) / size,
		seed_cost = r1$plot1_totCostSeed / size,
		fertilizer_used = (r1$plot1_qtyNPK + r1$plot1_qtyUrea + r1$plot1_qtyDAP) > 0,
		fertilizer_type = paste0(ifelse(r1$plot1_qtyNPK > 0, "NPK;", ""), ifelse(r1$plot1_qtyUrea > 0, "urea;", ""), ifelse(r1$plot1_qtyDAP > 0, "DAP;", "")),
		fertilizer_amount = npk + urea + dap,
		N_fertilizer = ifelse(r1$plot1_qtyNPK > 0, NA, urea * 0.46 + dap * 0.18),
		P_fertilizer = ifelse(r1$plot1_qtyNPK > 0, NA, dap * 0.201),
		K_fertilizer = ifelse(r1$plot1_qtyNPK > 0, NA, 0),
		fertilizer_cost = r1$plot1_totFertCost / size,
		OM_used = r1$plot1_qtyManure > 0,
		OM_type = ifelse(r1$plot1_qtyManure > 0, "farmyard manure", "none"),
		OM_amount = ifelse(r1$plot1_qtyManure == 9999, NA, r1$plot1_qtyManure) / size,
		herbicide_used = r1$plot1_qtyHerbcdeUsd > 0,
		herbicide_cost = ifelse(r1$plot1_qtyHerbcdeUsd > 0, r1$plot1_totCostHerbcdeUsd, 0) / size,
		biocide_used = r1$plot1_qtyPestcdeUsd > 0,
		biocide_cost = ifelse(r1$plot1_qtyPestcdeUsd > 0, r1$plot1_totCostPestcdeUsd, 0) / size,
		currency = "XOF",
		weeding_times = as.integer(r1$plot1_weednFreq),
		weeding_labour = (r1$plot1_weednMale + r1$plot1_weednFem + r1$plot1_weednMaleChild + r1$plot1_weednFemaleChild) / size,
		fertilizer_labour = (r1$plot1_fertAppMale + r1$plot1_fertAppFem + r1$plot1_fertAppMaleChild + r1$plot1_fertAppFemaleChild) / size,
		pest_severity = tolower(r1$plot1_insectSevrty),
		disease_severity = tolower(r1$plot1_diseaseSevrty),
		drought_stress = tolower(r1$plot1_drghtSevrty),
		flood_stress = tolower(r1$plot1_wtrloggnSevrty)
	)
	d$plot_labour <- rowSums(r1[c("plot1_lndPrepMale", "plot1_lndPrepFem", "plot1_lndPrepMaleChild", "plot1_lndPrepFemaleChild",
		"plot1_plantnMale", "plot1_plantnFem", "plot1_plantnMaleChild", "plot1_plantnFemaleChild",
		"plot1_fertAppMale", "plot1_fertAppFem", "plot1_fertAppMaleChild", "plot1_fertAppFemaleChild",
		"plot1_weednMale", "plot1_weednFem", "plot1_weednMaleChild", "plot1_weednFemaleChild",
		"plot1_hrvstnMale", "plot1_hrvstnFem", "plot1_hrvstMaleChild", "plot1_hrvstFemaleChild",
		"plot1_trnsptMale", "plot1_trnsptFem", "plot1_trnsptMaleChild", "plot1_trnsptFemaleChild")])

	d <- d[!is.na(d$crop), ]
	d$intercrops <- gsub(";$", "", d$intercrops)
	d$intercrops[d$intercrops == ""] <- NA
	d$variety_type <- gsub(";$", "", d$variety_type)
	d$variety_type[d$variety_type == ""] <- NA
	d$fertilizer_type <- gsub(";$", "", d$fertilizer_type)
	d$fertilizer_type[d$fertilizer_type == ""] <- "none"
	d$OM_amount[(d$OM_amount > 0) & (d$OM_amount < 50)] <- NA
	d$weeding_times[d$weeding_times > 10] <- NA

	none <- c("not a problem", "not experienced")
	d$pest_severity[d$pest_severity %in% none] <- "none"
	d$disease_severity[d$disease_severity %in% none] <- "none"
	d$drought_stress[d$drought_stress %in% none] <- "none"
	d$flood_stress[d$flood_stress %in% none] <- "none"

	d$yield_part <- c("pearl millet"="grain", maize="grain", sorghum="grain", rice="grain", groundnut="seed", cowpea="seed", sesame="seed",
		soybean="seed", sweetpotato="roots", cassava="roots", yam="tubers", potato="tubers", vegetable="none")[d$crop]
	d$yield_part[d$crop == "vegetable"] <- NA

	dry_crop <- d$yield_part %in% c("grain", "seed")
	harvest <- d$dry
	harvest[!dry_crop & (d$dry == 0)] <- d$fresh[!dry_crop & (d$dry == 0)]
	harvest[harvest == 0] <- NA
	d$yield <- harvest / d$field_size
	highest <- ifelse(d$crop %in% c("maize", "rice"), 10000, ifelse(dry_crop, 5000, 100000))
	d$yield[d$yield < 10 | d$yield > highest] <- NA
	d$seed_rate[dry_crop & d$seed_rate > 300] <- NA
	d$dry <- d$fresh <- NULL
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)

	d <- merge(d, fld, by=c("hhid", "field_id"), all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$irrigation_method[d$irrigated %in% FALSE] <- "none"
	d$irrigation_source[d$irrigated %in% FALSE] <- "none"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	animals <- c("Cattle"="cattle", "Donkeys"="donkey", "Horses"="horse", "Goats"="goat", "Sheep"="sheep", "Ram"="sheep", "Rabbits"="rabbit",
		"Poultry (Chicken, Guinea fowl, Ducks)"="poultry", "Doves/pigeons"="pigeon", "Pigs"="pig")
	long <- data.frame(
		hhid = as.character(r4$HOUSEHOLD),
		animal = animals[r4$LIVESTOCK_ASSETS],
		heads = r4$qtyLvstck
	)
	long <- long[!is.na(long$animal) & long$heads > 0 & (long$hhid %in% d$hhid), ]
	long <- aggregate(heads ~ hhid + animal, data=long, sum)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}

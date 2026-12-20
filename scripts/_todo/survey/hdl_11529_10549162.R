# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Agricultural Lime Profitability in Rwanda (2022)

Household survey of lime use and crop harvest on farm subplots in Rwanda.
"

	issues <- "
	Lime is a three-season total divided by current subplot area, so some rates exceed single-season bounds.
	Yield, N, and P outliers from tiny subplot areas are kept as recorded.
	Harvest codes -99 and 99999 set to missing, leaving some yield NA.
	English province names remapped to GADM adm1; district centroids used when household GPS missing.
	"

	notes <- "
	Agricultural-lime profitability household survey on farm subplots in Rwanda, 2022 season A.
	Dry grain or tuber weight (kg) divided by subplot area (ha) gives yield; yield_isfresh is FALSE.
	DAP is 18 percent N and 20.1 percent elemental P; urea is 46 percent N. NPS/NPK grades are unstated.
	Herbicide quantity is kg or litres, not active ingredient, so only herbicide_used is stored.
	Fertilizer, lime, and herbicide recorded once per subplot and shared across intercrop component rows.
	Livestock herd counts from Module_21 stored in long format; beehive counts omitted (not in terminag animals).
	Not processed: Costs, labour hours, stress scores, payment methods, and willingness-to-pay modules.
	Not processed: NPS/NPK/blended fertilizer quantities (nutrient grades not stated) and fresh-harvest columns.
	Not processed: Seed quantity (kg or number mixed), social-network, credit, extension, and asset modules.
	Not processed: Beehive counts, unspecified soil types, and confidential plot location names.
	"

	uri <- "hdl:11529/10549162"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; RAB",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Module_01.csv"]
	f12 <- ff[basename(ff) == "Module_12.csv"]
	f21 <- ff[basename(ff) == "Module_21.csv"]

	# Household roster and GPS (400 households)
	r1 <- read.csv(f1, na.strings=c("", "NA"))
	# Subplot crop, fertilizer, lime, and harvest records (711 rows)
	r <- read.csv(f12, na.strings=c("", "NA"))
	# Livestock ownership by animal type
	r21 <- read.csv(f21, na.strings=c("", "NA"))

	crop_of <- c(
		"Irish potato"="potato", "Maize"="maize", "Common beans"="common bean",
		"Wheat"="wheat", "Faba/horse bean"="faba bean", "Sweet potato"="sweetpotato",
		"Field peas"="pea", "Sorghum"="sorghum", "Chick-peas"="chickpea",
		"Banana"="banana", "Cabbage"="cabbage", "Barley"="barley", "Cassava"="cassava"
	)
	part_of <- c(
		potato="tubers", maize="grain", "common bean"="seed", wheat="grain",
		"faba bean"="seed", sweetpotato="roots", pea="seed", sorghum="grain",
		chickpea="seed", banana="fruit", cabbage="leaves", barley="grain", cassava="roots"
	)
	seed_map <- c(
		"Own saved seed"="own saved seed",
		"Agro vets"="agrovet",
		"Private seed suppliers/companies"="private company",
		"Trader/shopkeeper"="trader",
		"Local seed producers"="local seed producer",
		"Local market/open-air"="local market",
		"Farmer to farmer trading"="farmer to farmer",
		"Farmer to farmer seed exchange"="farmer exchange",
		"Farmer groups/Coops"="cooperative",
		"Government extension"="government extension",
		"Provided free by NGOs/govt"="seed aid",
		"Research centres"="research center",
		"Other (specify)..................."="other"
	)
	tenure_map <- c("Owned"="owned", "Rented in"="rented in", "Borrowed in"="borrowed", "Shared in"="shared")
	soil_map <- c("Clay"="clay", "Loam"="loam", "Sandy"="sand", "Sandy loam"="sandy loam", "Clay loam"="clay loam")
	animal_map <- c(
		"Indigenous  cows"="cattle", "Indigenous cows"="cattle",
		"Cross bred/exotic c"="cattle", "Cross bred/exotic co"="cattle", "Cross bred/exotic cq"="cattle",
		"Oxen"="cattle", "Bulls"="cattle", "Heifers"="cattle", "Calves"="cattle",
		"Small livestock (she"="sheep", "Small livestock (sh"="sheep", "Small livest (sheep"="sheep",
		"Small livestock(goat"="goat", "Small livestock(gaot"="goat",
		"Poultry (local chick"="poultry", "Poultry (local chic"="poultry",
		"Pig"="pig", "Donkeys"="donkey", "Horse"="horse", "Mule"="mule"
	)
	plant_map <- c("Broadcast"="broadcasting", "broadcast"="broadcasting", "Row plant"="line sowing",
		"row plant"="line sowing", "Line sowing"="line sowing", "Transplanting"="transplanting")

	# Missing harvest codes and non-positive areas
	kg <- as.numeric(r$TOTAL_HARVESTED_PER_SUB_PLOT_MA0)
	kg[kg %in% c(-99, 99999)] <- NA_real_
	kg_ic <- as.numeric(r$TOTAL_HARVESTED_PER_SUB_PLOT_IF0)
	kg_ic[kg_ic %in% c(-99, 99999)] <- NA_real_
	area <- as.numeric(r$SUB_PLOT_AREA_HA)
	area[!is.na(area) & area <= 0] <- NA_real_
	hq <- as.numeric(r$QUANTITY_OF_HERBICIDE_USED_ON_TH)
	hq[hq < 0 | hq %in% c(99999)] <- NA_real_
	dap <- as.numeric(r$QUANDAP)
	dap[dap < 0 | dap %in% c(99999)] <- NA_real_
	urea <- as.numeric(r$QUANTITY_OF_FERTILIZER_UREA_USED)
	urea[urea < 0 | urea %in% c(99999)] <- NA_real_
	lime_kg <- as.numeric(r$QUANTITY_APPLIED_DURING_THE_LAST)
	lime_kg[lime_kg < 0 | lime_kg %in% c(99999)] <- NA_real_
	manure <- as.numeric(r$QUANTITY_OF_MANUR_APPLIED_IN_201)
	manure[manure < 0 | manure %in% c(99999)] <- NA_real_

	crop <- unname(crop_of[as.character(r$MAIN_CROP_GROWN_ON_SUB_PLOT)])
	icrop <- unname(crop_of[as.character(r$CROP_INTERCROPPED_ON_SUB_PLOT)])
	ftypes <- character(nrow(r))
	has_dap <- !is.na(dap) & dap > 0
	has_urea <- !is.na(urea) & urea > 0
	ftypes[has_dap & has_urea] <- "DAP; urea"
	ftypes[has_dap & !has_urea] <- "DAP"
	ftypes[!has_dap & has_urea] <- "urea"
	ftypes[ftypes == ""] <- NA_character_

	dh <- data.frame(
		hhid = as.character(r1$ACID_LIME_DIC_ID),
		country = "Rwanda",
		adm1 = carobiner::fix_name(r1$PROVNC, "title"),
		adm2 = carobiner::fix_name(r1$DISTRICT_WOREDA, "title"),
		adm3 = carobiner::fix_name(r1$SECTOR_1, "title"),
		location = carobiner::fix_name(r1$VILLAGE, "title"),
		latitude = as.numeric(r1$LATITUDE_NORTH_DECIMAL_DEGREES),
		longitude = as.numeric(r1$LONGITUDE_EAST_DECIMAL_DEGREES),
		elevation = as.numeric(r1$ALTITUDE_METER_ABOVE_SEA_LEVEL),
		hh_size = as.numeric(r1$FAMILY_SIZE),
		sex = tolower(as.character(r1$SEX_OF_HOUSEHOLD_HEAD)),
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)
	dh$adm1[dh$adm1 == "Northern"] <- "Amajyaruguru"
	dh$adm1[dh$adm1 == "Southern"] <- "Amajyepfo"
	dh$adm1[dh$adm1 == "Western"] <- "Iburengerazuba"
	dh$sex[dh$sex %in% c("", "na")] <- NA_character_
	# District centroid fallback when household GPS missing
	geo <- data.frame(
		adm2 = c("Burera", "Nyamagabe", "Nyaruguru", "Ngororero"),
		longitude_adm = c(29.8266, 29.4699, 29.5170, 29.5695),
		latitude_adm = c(-1.4662, -2.4114, -2.6944, -1.8778),
		geo_uncertainty_adm = c(22162, 25330, 25561, 23866)
	)
	dh <- merge(dh, geo, by="adm2", all.x=TRUE)
	miss_geo <- is.na(dh$latitude) | is.na(dh$longitude)
	dh$latitude[miss_geo] <- dh$latitude_adm[miss_geo]
	dh$longitude[miss_geo] <- dh$longitude_adm[miss_geo]
	dh$geo_from_source[miss_geo] <- FALSE
	dh$geo_uncertainty <- ifelse(miss_geo, dh$geo_uncertainty_adm, 50)
	dh$geo_source <- ifelse(miss_geo, "GADM 4.1, adm2", "household GPS")
	dh$longitude_adm <- dh$latitude_adm <- dh$geo_uncertainty_adm <- NULL

	dp <- data.frame(
		hhid = as.character(r$ACID_LIME_DIC_ID),
		plot_id = paste(r$PLOT_ID_START_WITH_ONE_WITH_LIME, r$SUB_PLOT_ID, sep="_"),
		crop = crop,
		variety = as.character(r$VARIETY_GROWN_ON_SUB_PLOT),
		intercrops = icrop,
		yield_part = unname(part_of[crop]),
		yield = kg / area,
		yield_isfresh = FALSE,
		field_size = area,
		land_tenure = unname(tenure_map[as.character(r$SUB_PLOT_TENURE)]),
		seed_source = unname(seed_map[as.character(r$MAIN_SOURCE_OF_SEED)]),
		soil_type = unname(c(Clay="clay", Loamy="loam", Sandy="sand")[as.character(r$WHAT_IS_THE_SOIL_TYPE_OF_THIS_SU)]),
		previous_crop = unname(crop_of[as.character(r$PREVIOUS_CROP_S_GROWN_1)]),
		residue_prevcrop_used = NA,
		OM_used = NA,
		OM_amount = manure / area,
		OM_type = ifelse(!is.na(manure) & manure > 0, "farmyard manure", NA_character_),
		lime = lime_kg / area,
		fertilizer_type = ftypes,
		N_fertilizer = (dap * 0.18 + urea * 0.46) / area,
		P_fertilizer = (dap * 0.201) / area,
		herbicide_used = ifelse(is.na(hq), NA, hq > 0),
		planting_method = unname(plant_map[as.character(r$PLANTING_METHOD)])
	)
	dp$variety[dp$variety %in% c("", "NA", "na")] <- NA_character_
	res_raw <- tolower(as.character(r$WERE_CROP_RESIDUES_LEFT_ON_THIS_))
	dp$residue_prevcrop_used <- ifelse(res_raw %in% c("yes", "1"), TRUE, ifelse(res_raw %in% c("no", "0"), FALSE, NA))
	om_raw <- tolower(as.character(r$WAS_COMPOST_USED_ON_THIS_SUB_PLO))
	dp$OM_used <- ifelse(om_raw %in% c("yes", "1"), TRUE, ifelse(om_raw %in% c("no", "0"), FALSE, NA))

	# Split harvested intercrops into companion rows sharing plot_id
	iok <- !is.na(icrop) & !is.na(kg_ic)
	extra <- dp[iok, ]
	extra$crop <- icrop[iok]
	extra$yield_part <- unname(part_of[extra$crop])
	extra$variety <- NA_character_
	extra$yield <- (kg_ic / area)[iok]
	extra$intercrops <- crop[iok]
	dp$intercrops[!is.na(dp$intercrops)] <- icrop[!is.na(dp$intercrops)]
	# Swap naming: main row lists companion in intercrops; companion row lists main crop
	dplots <- carobiner::bindr(dp[!is.na(dp$crop), ], extra)
	dplots$trial_id <- paste(dplots$hhid, dplots$plot_id, dplots$crop, sep="_")
	# Disambiguate rare duplicate trial_id
	dplots$copy <- ave(seq_len(nrow(dplots)), dplots$trial_id, FUN=seq_along)
	dplots$trial_id[dplots$copy > 1] <- paste(dplots$trial_id[dplots$copy > 1], dplots$copy[dplots$copy > 1], sep="_")
	dplots$copy <- NULL

	d <- merge(dh, dplots, by="hhid")

	# Livestock long format
	anim <- unname(animal_map[trimws(as.character(r21$ANIMAL_TYPE))])
	own <- tolower(as.character(r21$DOES_THE_HOUSEHOLD_OWN1)) == "yes"
	dlong <- data.frame(
		hhid = as.character(r21$ACID_LIME_DIC_ID),
		animal = anim,
		heads = as.numeric(r21$NO_OWNED1)
	)
	dlong <- dlong[own & !is.na(dlong$animal) & !is.na(dlong$heads) & dlong$heads > 0, ]
	# Sum duplicate animal types within household (e.g. cows + oxen -> cattle)
	dlong <- aggregate(heads ~ hhid + animal, data=dlong, FUN=sum)
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}

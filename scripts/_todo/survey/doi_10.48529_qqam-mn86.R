# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Enquête Agricole de Conjoncture Intégrée 2014

Les objectifs de l'EACI sont de :
- obtenir des données fondamentales du secteur rural;
- fournir des données détaillées sur les caractéristiques conjoncturelles des exploitations à des niveaux décentralisés;
- obtenir des renseignements détaillés sur les caractéristiques de la population agricole et sur les divers facteurs de production (type et quantité d'engrais, de pesticides, de semences, l'irrigation, le crédit, etc..);
- fournir des informations sur la participation des femmes à l'agriculture.
"

issues <- "
	No yield for harvests in sheaves (262), and carts of rice, groundnut, cowpea, etc. (78); they are not threshed.
	No yield if the kg per unit is not plausible (119 harvests), e.g. a 100 kg sack of 1 kg.
	No yield for harvests of 0 kg (424) or if the harvest was not reported as finished (431).
	No yield for several pure crops on one plot without their own area (546 records).
	Yields set to NA: 245 that are too high and 7 below 1 kg/ha (limits in the notes).
	The labels of the fertilizer units (1 kg, 2 sack, 3 donkey cart, 4 ox cart) do not fit the amounts.
	Unit 3 (1,332 amounts) is taken as a bag of 50 kg, as in the survey of 2017 (doi:10.48529/0v50-h966).
	Fertilizer amounts in units 2 and 4 (791) are NA.
	The composition of NPK and other fertilizer is not known; N, P and K are NA if they were used.
	Some amounts of seed may be in kg although the unit is gram; rates below 0.1 kg/ha are NA.
	The part of roselle that was harvested is not known (leaves, calyces, seeds or fiber).
"

notes <- "
	One record for each crop on each plot (block and parcel) in 2014. Only the 'heavy' sample has these data.
	Crops and areas are from the first visit; harvests and inputs are from the second visit.
	field_size is the plot: GPS area if it was measured, else the farmer's estimate. 99 is a missing value.
	Yield is the harvest divided by the area with the crop (field_size times the share of the plot).
	The harvest is the number of units times the kg per unit that the respondent gave.
	Yields of millet, sorghum and maize are similar for carts and sacks; carts were taken as grain.
	expected_yield is what the farmer expected at the first visit.
	Values per ha are NA if the crop area is below 0.005 ha.
	Highest yields: 10,000 kg/ha for grain, seed, leaves (not cabbage) and cotton, 100,000 for others.
	Seed rates above 1,000 kg/ha are NA.
	Planting is in 2014. Harvest is in 2014 for July to December, and in 2015 for January and February.
	irrigated is TRUE for irrigated crops only, not for flooded land and lowlands.
	N_splits is the number of fertilizer applications.
	insecticide_used is for 'pesticides', which are asked next to fungicides and herbicides.
	Coordinates are those of the cluster, displaced by up to 10 km. Others are the center of the commune.
	Dah is roselle, as in the survey of 2017 (doi:10.48529/0v50-h966). Oseille verte is sorrel.
	The date of the interview can not be linked to the households.
	NOT PROCESSED: tree crops, amounts of manure and pesticides, labor, stocks, livestock and household sections.
"

	uri <- "doi:10.48529/qqam-mn86"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;expected_yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0,
		data_citation = "Cellule de Planification et de Statistiques. Enquête Agricole de Conjoncture Intégrée 2014. World Bank. https://doi.org/10.48529/qqam-mn86"
	)

	rgeo <- read.csv(ff[basename(ff) == "eaci_geovariables_2014.csv"])
	rp <- read.csv(ff[basename(ff) == "eaciexploi_p1.csv"], fileEncoding = "latin1")
	rc <- read.csv(ff[basename(ff) == "eaciculture_p1.csv"], fileEncoding = "latin1")
	rs <- read.csv(ff[basename(ff) == "eacis1e_p2.csv"], fileEncoding = "latin1")
	rh <- read.csv(ff[basename(ff) == "eacis3a_p2.csv"], fileEncoding = "latin1")
	rf <- read.csv(ff[basename(ff) == "eacis2c_p2.csv"], fileEncoding = "latin1")

	crops <- data.frame(
		code = c(
			101:107, 110:113, 120:124, 130:131, 201:205, 207:222, 401:403, 601:602, 701, 703, 901:911
		),
		crop = c(
			"pearl millet", "sorghum", "rice", "maize", "wheat", "barley", "fonio",
			"sweetpotato", "yam", "cassava", "taro",
			"cowpea", "groundnut", "bambara groundnut", "soybean", "sesame",
			"pea", "ginger",
			"tomato", "onion", "shallot", "garlic", "chili pepper",
			"carrot", "okra", "lettuce", "potato", "eggplant", "cucumber", "watermelon", "melon",
			"squash", "sorrel", "roselle", "cabbage", "mint", "beetroot", "green bean", "bell pepper",
			"cotton", "tobacco", "roselle",
			"cowpea", "cowpea",
			"sisal", "bottle gourd",
			"tiger nut", "cloves", "spinach", "celery", "parsley", "african eggplant", "radish", "turnip", "leek", "amaranth", "pea"
		),
		part = c(
			"grain", "grain", "grain", "grain", "grain", "grain", "grain",
			"roots", "tubers", "roots", "roots",
			"seed", "seed", "seed", "seed", "seed",
			"seed", "rhizome",
			"fruit", "bulbs", "bulbs", "bulbs", "fruit",
			"roots", "fruit", "leaves", "tubers", "fruit", "fruit", "fruit", "fruit",
			"fruit", "leaves", NA, "leaves", "leaves", "roots", "pod", "fruit",
			"bolls", "leaves", NA,
			"seed", NA,
			"leaves", "fruit",
			"tubers", "flowers", "leaves", "leaves", "leaves", "fruit", "roots", "roots", "leaves", "leaves", "seed"
		)
	)

	# plausible weight (kg) of one local unit
	units <- data.frame(
		# cart, granary, sack, basin, basket, calabash, moude, other. Sheaves (9) are not threshed
		code = c(2, 3, 4, 5, 6, 7, 8, 10),
		low = c(50, 50, 20, 5, 1, 0.5, 1, 1),
		high = c(750, 5000, 150, 60, 110, 40, 10, 1500)
	)

### crops on the plots (first visit)
	key <- c("cluster", "household", "extension", "block", "parcel")
	d <- data.frame(
		cluster = rc$grappe,
		household = rc$menage,
		extension = rc$extension,
		block = rc$s1cq01,
		parcel = rc$s1cq02,
		code = rc$s1cq03,
		mixed1 = c(FALSE, TRUE)[match(rc$s1cq05, 1:2)],
		share1 = rc$s1cq06 / 100,
		variety = c("BG 90-2", "Gambiaka", "Gambiaka Suruni", "Adny11", "Nerica")[match(rc$s1cq08, 1:5)],
		variety_type = c("local", "improved", "improved", "improved", "improved")[match(rc$s1cq09, 1:5)],
		seed_kg = rc$s1cq10a * c(0.001, 1)[match(rc$s1cq10b, 1:2)],
		plant_day = rc$s1cq11a,
		plant_month = rc$s1cq11b,
		qty = rc$s1cq13a,
		unit = rc$s1cq13b,
		unit_kg = rc$s1cq13c
	)
	d <- d[which(d$code != 999), ]
	d$variety[d$code != 103] <- NA
	d$seed_kg[which(d$seed_kg <= 0 | d$seed_kg >= 9999)] <- NA
	# the first visit was from July to December 2014
	d$plant_month[!(d$plant_month %in% 1:11)] <- NA
	d$planting_date <- paste0("2014-", formatC(d$plant_month, width = 2, flag = "0"), "-", formatC(d$plant_day, width = 2, flag = "0"))
	# no day, or a day that does not exist
	i <- is.na(as.Date(d$planting_date, optional = TRUE))
	d$planting_date[i] <- substr(d$planting_date[i], 1, 7)
	d$planting_date[is.na(d$plant_month)] <- NA

	# harvest that the farmer expected at the first visit
	i <- match(d$unit, units$code)
	d$unit_kg[which(d$unit_kg < units$low[i] | d$unit_kg > units$high[i])] <- NA
	d$unit_kg[which(d$unit == 1)] <- ifelse(d$unit_kg[which(d$unit == 1)] %in% 1 | d$unit_kg[which(d$unit == 1)] == d$qty[which(d$unit == 1)], 1, NA)
	d$unit_kg[which(d$unit == 9 | d$unit == 99 | (d$unit == 2 & !(d$code %in% c(101, 102, 104:107, 401))))] <- NA
	d$expected_kg <- d$qty * d$unit_kg
	d$expected_kg[which(d$expected_kg <= 0)] <- NA
	d <- d[, setdiff(names(d), c("plant_day", "plant_month", "qty", "unit", "unit_kg"))]

### system and share of the plot at the second visit
	ds <- data.frame(
		cluster = rs$grappe,
		household = rs$menage,
		extension = rs$extension,
		block = rs$s1eq01,
		parcel = rs$s1eq02,
		code = rs$s1eq03b,
		mixed2 = c(FALSE, TRUE)[match(rs$s1eq07, 1:2)],
		share2 = rs$s1eq08 / 100
	)
	ds <- ds[which(ds$code != 999), ]
	ds <- ds[!duplicated(ds[, c(key, "code")]), ]

### harvest (second visit)
	dh <- data.frame(
		cluster = rh$grappe,
		household = rh$menage,
		extension = rh$extension,
		block = rh$s3aq01,
		parcel = rh$s3aq02,
		code = rh$s3aq03b,
		finished = rh$s3aq05,
		qty = rh$s3aq08a,
		unit = rh$s3aq08b,
		unit_kg = rh$s3aq08c,
		season_constraint = c("drought", "excess water", "fire", "animals", "pests", "disease", "theft", "other", "other")[match(rh$s3aq11, 1:9)],
		sold_qty = rh$s3aq23a,
		sold_unit = rh$s3aq23b,
		sold_kg = rh$s3aq23c,
		sold_xof = rh$s3aq24
	)
	dh$season_constraint[which(rh$s3aq09 == 2)] <- "none"
	# last day of the harvest, or the first if that is not known. The second visit was from December 2014 to February 2015
	day <- ifelse(rh$s3aq07b %in% 1:12, rh$s3aq07a, rh$s3aq04a)
	month <- ifelse(rh$s3aq07b %in% 1:12, rh$s3aq07b, rh$s3aq04b)
	month[!(month %in% c(1:2, 7:12))] <- NA
	dh$harvest_date <- paste0(ifelse(month > 6, 2014, 2015), "-", formatC(month, width = 2, flag = "0"), "-", formatC(day, width = 2, flag = "0"))
	i <- is.na(as.Date(dh$harvest_date, optional = TRUE))
	dh$harvest_date[i] <- substr(dh$harvest_date[i], 1, 7)
	dh$harvest_date[is.na(month)] <- NA
	dh <- dh[which(dh$code != 999), ]

	i <- match(dh$unit, units$code)
	dh$unit_kg[which(dh$unit_kg < units$low[i] | dh$unit_kg > units$high[i])] <- NA
	# harvest in kg: the weight is 1, or the total is given again
	i <- which(dh$unit == 1)
	dh$unit_kg[i] <- ifelse(dh$unit_kg[i] %in% 1 | dh$unit_kg[i] == dh$qty[i], 1, NA)
	# sheaves, and carts of rice, groundnut, cowpea, etc. are not threshed
	dh$unit_kg[which(dh$unit == 9 | (dh$unit == 2 & !(dh$code %in% c(101, 102, 104:107, 401))))] <- NA
	dh$kg <- dh$qty * dh$unit_kg
	dh$kg[which(dh$kg <= 0 | dh$finished != 1)] <- NA
	i <- which(dh$sold_unit == 1)
	dh$sold_kg[i] <- 1
	dh$crop_price <- dh$sold_xof / (dh$sold_qty * dh$sold_kg)
	dh$crop_price[which(dh$crop_price < 20 | dh$crop_price > 5000)] <- NA
	# more than one harvest of the same crop on a plot
	dkey <- do.call(paste, dh[, c(key, "code")])
	dh$kg[dkey %in% dkey[duplicated(dkey)]] <- NA
	dh$harvested <- TRUE
	dh <- dh[!duplicated(dkey), c(key, "code", "harvested", "kg", "harvest_date", "season_constraint", "crop_price")]

### plots
	dp <- data.frame(
		cluster = rp$grappe,
		household = rp$menage,
		extension = rp$extension,
		block = rp$s1bq01,
		parcel = rp$s1bq02,
		gps_ha = rp$s1bq05a,
		farmer_ha = rp$s1bq10,
		field_distance = rp$s1bq12,
		land_tenure = c("owned", "owned", "used free of charge", "rented in", "shared rent", "pledge", "other")[match(rp$s1bq17, 1:7)],
		landscape_position = c("plain", "plateau", "valley", "slope", "slope", "wadi")[match(rp$s1bq26, 1:6)],
		slope_class = c("flat", "flat", NA, "gentle slope", "steep slope", NA)[match(rp$s1bq26, 1:6)],
		soil_texture = c("sand", "clay")[match(rp$s1bq27, 1:2)],
		irrigated = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE)[match(rp$s1bq36, 1:6)],
		irrigation_source = c("river", "pond", "dam", "groundwater", "groundwater", "unknown")[match(rp$s1bq37, 1:6)],
		irrigation_lifting = c("motorized pump", "gravity", "manual")[match(rp$s1bq38, 1:3)],
		land_prep_traction = c("none", "manual", "animal", "manual;animal", "tractor", "manual;tractor", "animal;tractor")[match(rp$s1bq44, 1:7)]
	)
	# 99 is a missing value
	dp$gps_ha[which(rp$s1bq06 != 1 | dp$gps_ha <= 0 | dp$gps_ha >= 99)] <- NA
	dp$farmer_ha[which(dp$farmer_ha <= 0 | dp$farmer_ha >= 99)] <- NA
	dp$field_distance[which(dp$field_distance >= 99)] <- NA
	i <- which(!dp$irrigated)
	dp$irrigation_source[i] <- "none"
	dp$irrigation_lifting[i] <- NA

### inputs
	di <- data.frame(
		cluster = rf$grappe,
		household = rf$menage,
		extension = rf$extension,
		block = rf$s2cq01,
		parcel = rf$s2cq02,
		manure = c(TRUE, FALSE)[match(rf$s2cq04, 1:2)],
		compost = c(TRUE, FALSE)[match(rf$s2cq09, 1:2)],
		other = c(TRUE, FALSE)[match(rf$s2cq15, 1:2)],
		fertilizer_used = c(TRUE, FALSE)[match(rf$s2cq21, 1:2)],
		N_splits = as.integer(rf$s2cq23),
		biocide_used = c(TRUE, FALSE)[match(rf$s2cq26, 1:2)],
		insecticide_used = rf$s2cq29a > 0,
		fungicide_used = rf$s2cq29c > 0,
		herbicide_used = rf$s2cq29e > 0
	)
	di$OM_used <- di$manure | di$compost | di$other
	di$OM_type <- gsub("^;", "", paste0(ifelse(di$manure %in% TRUE, "farmyard manure", ""), ifelse(di$compost %in% TRUE, ";compost", ""), ifelse(di$other %in% TRUE, ";unknown", "")))
	di$OM_type[which(!di$OM_used)] <- "none"
	di$OM_type[is.na(di$OM_used)] <- NA
	i <- which(!di$biocide_used)
	di$insecticide_used[i] <- di$fungicide_used[i] <- di$herbicide_used[i] <- FALSE
	di$N_splits[!(di$N_splits %in% 1:6)] <- NA
	di$N_splits[which(!di$fertilizer_used)] <- 0L
	di$fertilizer_date <- paste0("2014-", formatC(rf$s2cq22b, width = 2, flag = "0"), "-", formatC(rf$s2cq22a, width = 2, flag = "0"))
	i <- is.na(as.Date(di$fertilizer_date, optional = TRUE))
	di$fertilizer_date[i] <- substr(di$fertilizer_date[i], 1, 7)
	di$fertilizer_date[!(rf$s2cq22b %in% 4:12)] <- NA

	# urea, DAP, NPK and other fertilizer in kg (1) or bags of 50 kg (3). The weight of the units 2 and 4 is not known
	qty <- cbind(rf$s2cq25a, rf$s2cq25c, rf$s2cq25e, rf$s2cq25g)
	unit <- cbind(rf$s2cq25b, rf$s2cq25d, rf$s2cq25f, rf$s2cq25h)
	used <- qty > 0
	used[which(!di$fertilizer_used), ] <- FALSE
	kg <- ifelse(qty < 2000, qty, NA) * c(1, NA, 50, NA)[match(unit, 1:4)]
	kg[used %in% FALSE] <- 0
	di$fert_kg <- rowSums(kg)
	products <- c("urea", "DAP", "NPK", "unknown")
	di$fertilizer_type <- apply(used, 1, function(i) paste(products[which(i)], collapse = ";"))
	di$fertilizer_type[which(di$fertilizer_used & di$fertilizer_type == "")] <- "unknown"
	di$fertilizer_type[which(!di$fertilizer_used)] <- "none"
	di$fertilizer_type[is.na(di$fertilizer_used)] <- NA
	# used, but no amounts
	di$fert_kg[which(di$fertilizer_used & di$fert_kg == 0)] <- NA
	# the composition of NPK and other fertilizer is not known
	mix <- ifelse(kg[, 3] == 0 & kg[, 4] == 0 & !is.na(di$fert_kg), 0, NA)
	di$N_kg <- kg[, 1] * 0.46 + kg[, 2] * 0.18 + mix
	di$P_kg <- kg[, 2] * 0.201 + mix
	di$K_kg <- mix
	di <- di[, setdiff(names(di), c("manure", "compost", "other"))]
	# different records for the same plot
	dkey <- do.call(paste, di[, key])
	di <- di[!(dkey %in% dkey[duplicated(dkey)]), ]

### combine
	d <- merge(d, dh, by = c(key, "code"), all = TRUE)
	d <- merge(d, ds, by = c(key, "code"), all.x = TRUE)
	d <- merge(d, dp, by = key, all.x = TRUE)
	d <- merge(d, di, by = key, all.x = TRUE)

	i <- match(d$code, crops$code)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$part[i]
	# no crop identified
	d <- d[!is.na(d$crop), ]

	# the other crops on the plot
	pkey <- do.call(paste, d[, key])
	pcrops <- tapply(d$crop, pkey, unique)
	mixed <- ifelse(is.na(d$mixed2), d$mixed1, d$mixed2)
	d$intercrops <- "none"
	d$several <- FALSE
	for (i in which(mixed | pkey %in% pkey[duplicated(pkey)])) {
		oth <- setdiff(pcrops[[pkey[i]]], c(d$crop[i], NA))
		d$several[i] <- length(oth) > 0
		d$intercrops[i] <- ifelse(length(oth) > 0, paste(sort(oth), collapse = ";"), NA)
	}
	d$intercropped <- ifelse(is.na(mixed), d$several, mixed)
	d$intercrops[!d$intercropped] <- "none"

### areas and values per ha
	d$field_size <- ifelse(is.na(d$gps_ha), d$farmer_ha, d$gps_ha)
	# share of the plot with the crop: second visit, else first visit
	d$share1[which(d$share1 <= 0 | d$share1 > 1)] <- NA
	d$share2[which(d$share2 <= 0 | d$share2 > 1)] <- NA
	d$intercrop_fraction <- ifelse(is.na(d$share2), d$share1, d$share2)
	d$intercrop_fraction[!d$intercropped] <- 1
	area <- d$field_size * d$intercrop_fraction
	# no values per ha for areas smaller than 0.005 ha (50 m2)
	area[which(area < 0.005)] <- NA
	# pure stands of several harvested crops on one plot, without the area of each crop
	n <- tapply(d$harvested %in% TRUE, pkey, sum)
	i <- which(!d$intercropped & n[pkey] > 1)
	d$intercrop_fraction[i] <- area[i] <- NA
	field_ha <- d$field_size
	field_ha[which(field_ha < 0.005)] <- NA

	d$yield <- d$kg / area
	d$expected_yield <- d$expected_kg / area
	high <- ifelse(d$yield_part %in% c("grain", "seed", "flowers", "bolls") | (d$yield_part %in% "leaves" & d$crop != "cabbage"), 10000, 100000)
	d$yield[which(d$yield > high | d$yield < 1)] <- NA
	d$expected_yield[which(d$expected_yield > high | d$expected_yield < 1)] <- NA
	d$yield_isfresh <- TRUE
	d$crop_cut <- FALSE
	d$seed_rate <- d$seed_kg / area
	d$seed_rate[which(d$seed_rate < 0.1 | d$seed_rate > 1000 | !(d$yield_part %in% c("grain", "seed", "bolls")))] <- NA

	d$fertilizer_amount <- d$fert_kg / field_ha
	d$N_fertilizer <- d$N_kg / field_ha
	d$P_fertilizer <- d$P_kg / field_ha
	d$K_fertilizer <- d$K_kg / field_ha
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- NA
	i <- which(!d$fertilizer_used)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- 0
	d$planting_date[which(d$planting_date > d$harvest_date)] <- NA

### location
	region <- rp$s0aq01[match(d$cluster, rp$grappe)]
	d$adm1 <- c("Kayes", "Koulikoro", "Sikasso", "Ségou", "Mopti", "Timbuktu", "Gao", NA, "Bamako")[match(region, 1:9)]
	i <- match(d$cluster, rgeo$grappe)
	d$longitude <- rgeo$lon_dd_mod[i]
	d$latitude <- rgeo$lat_dd_mod[i]
	d$elevation <- rgeo$srtm_1k[i]
	d$geo_from_source <- !is.na(d$longitude)
	# displaced by up to 10 km in rural areas; the others are the center of the commune
	d$geo_uncertainty <- ifelse(rgeo$type[i] == "offset", 10000, NA)

	d$hhid <- paste(d$cluster, d$household, sep = "_")
	d$plot_id <- d$field_id <- paste(d$block, d$parcel, sep = "_")
	d$trial_id <- "1"
	d$country <- "Mali"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2014L
	d$currency <- "XOF"

	d <- d[, setdiff(names(d), c("cluster", "household", "extension", "block", "parcel", "code", "mixed1", "mixed2", "share1", "share2", "several", "harvested", "seed_kg", "expected_kg", "kg", "gps_ha", "farmer_ha", "fert_kg", "N_kg", "P_kg", "K_kg"))]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

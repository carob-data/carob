# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_income_share: share of the household income that comes from farming (class)
# hh_assets: most valuable goods owned by the household
# offfarm_worker: does a household member work on land of other people?
# plantation_area: land with plantation trees owned by the household (ha)
# grazing_access: does the household have access to pasture for grazing?
# woodlot_access: does the household have access to a wood lot or forest?
# crop_manager: household member(s) that manage the crop
# residue_use: what the residue (haulms) of the crop is used for

## DUPLICATE
# doi_10.25502_4NQ1-KV83_D ("Baseline Survey 2 - Liberia") has the same 400 households, with nearly identical data.
# This script is more complete. The script for 4NQ1-KV83 was moved to _duplicates.

carob_script <- function(path) {

"N2Africa Baseline Survey 1 - Liberia, 2012

N2Africa aims to contribute to increasing biological nitrogen fixation and
productivity of grain legumes among African smallholder farmers, thereby enhancing
soil fertility, improving household nutrition and increasing income levels. This
dataset covers the Liberia baseline survey, conducted 3 October-30 November 2012
across four action sites (Foya, Jorquelleh, Sannoyea, Zorzor) in the humid warm
tropics agroecological zone."

issues <- "
	Production in local units (bags, heads, gallons, bundles, pieces; about 60 records) has no weight per unit; yield is NA.
	24 households report 100 to 1000 acres of available cropping area, but crop less than 30 acres. Kept as reported.
	Does 'potatoes' refer to sweetpotato (assumed) or potato?
	Fertilizer amounts are not reported. N, P and K are only known (0) for unfertilized fields.
"

notes <- "
	The coordinates are swapped and have the wrong sign in the source, and are rounded to 0.1 degree. Corrected.
	Five villages have households with a different coordinate (that of another village) or none; these got the coordinate of the village.
	Dukorta longitude 1.3 is a typo for 10.3. Gbaota has no latitude; it got that of nearby villages.
	Karpie and Kpakamin fall just outside Liberia because of the rounding.
	The cropping season is assumed to be 2012, the year of the survey, for annual crops.
	The 'F/MC/C' column of h1_access_to_markets.csv is the mode of transport (foot, motorcycle, car), as it also has 'bicycle' and 'wheelbarrow'.
	percentage_sold entries that are not a percentage ('1bag', '3bags', 'not yet') are NA.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another rotation.
	Livestock numbers are in the long table. Dogs are excluded.
	NOT PROCESSED
	g1_legume_utilisation.csv: amount used for consumption and seed
	h1_access_to_markets.csv: costs of travel; it is not clear if they are per trip and in what currency
	a_demographic.csv: names and objectives of the community organisations
	d_livestock_ownership.csv: animals cared for but not owned
"

	uri <- "doi:10.25502/ckxj-2t51/d"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		carob_effort = 5,
		carob_contributor = "Oscar Bautista",
		carob_date = "2026-07-12",
		design = NA
	)

	f1  <- ff[basename(ff) == "general.csv"]
	f2  <- ff[basename(ff) == "a_demographic.csv"]
	f3  <- ff[basename(ff) == "b_income.csv"]
	f4  <- ff[basename(ff) == "c_labour.csv"]
	f5  <- ff[basename(ff) == "d_livestock_ownership.csv"]
	f6  <- ff[basename(ff) == "e1_e2_land_use.csv"]
	f7  <- ff[basename(ff) == "e3_land_use.csv"]
	f8  <- ff[basename(ff) == "e4_e6_land_use.csv"]
	f9  <- ff[basename(ff) == "f_crop_production.csv"]
	f10 <- ff[basename(ff) == "g1_legume_utilisation.csv"]
	f11 <- ff[basename(ff) == "g2_legume_utilisation.csv"]
	f12 <- ff[basename(ff) == "h1_access_to_markets.csv"]
	f13 <- ff[basename(ff) == "h2_h3_access_to_markets.csv"]

	r1  <- read.csv(f1, na.strings=c("", "NA"))
	r2  <- read.csv(f2, na.strings=c("", "NA"))
	r3  <- read.csv(f3, na.strings=c("", "NA"))
	r4  <- read.csv(f4, na.strings=c("", "NA"))
	r5  <- read.csv(f5, na.strings=c("", "NA"))
	r6  <- read.csv(f6, na.strings=c("", "NA"))
	r7  <- read.csv(f7, na.strings=c("", "NA"))
	r8  <- read.csv(f8, na.strings=c("", "NA"))
	r9  <- read.csv(f9, na.strings=c("", "NA"))
	r10 <- read.csv(f10, na.strings=c("", "NA"))
	r11 <- read.csv(f11, na.strings=c("", "NA"))
	r12 <- read.csv(f12, na.strings=c("", "NA"))
	r13 <- read.csv(f13, na.strings=c("", "NA"))

	# Shared crop standardization across crop production, rotation, and legume utilisation
	standardise_crop <- function(x) {
		x <- trimws(tolower(x))
		x[x == "corn"] <- "maize"
		x[x == "cass"] <- "cassava"
		x[x %in% c("bean", "beans", "beas", "big beans", "big bean",
		           "country beans", "country bean", "long beans", "long bean",
		           "brown beans", "brown bean")] <- "common bean"
		x[x %in% c("mung bean", "mung beans")] <- "mung bean"
		x[grepl("^cowpean?$", x)] <- "cowpea"
		x[x %in% c("benneyseed", "benneyseeds")] <- "sesame"
		x[x %in% c("potato", "potatoes", "potatoe", "potatos",
		           "patatoes", "potatoes leaf")] <- "sweetpotato"
		x[x %in% c("garden egg", "garden eggs", "gardenegg", "ground eggs")] <- "eggplant"
		x[x %in% c("biter-ball", "bitter", "bitter-ball", "bitterball",
		           "bitterballs", "bitterboy", "bitterbal")] <- "bitterball"
		x[grepl("^eddoe?s?$", x)] <- "eddo"
		x[x %in% c("ground", "ground nut", "ground nuts", "groundnu",
		           "groundnut", "groundnuts", "ground pea", "ground pean",
		           "ground peas", "peanut", "peanuts")] <- "groundnut"
		x[x %in% c("oil palm", "oilpalm", "palm")] <- "oil palm"
		x[x %in% c("sugar cane", "sugarcane")] <- "sugarcane"
		x[grepl("^oranges?$", x)] <- "orange"
		x[x %in% c("tomato", "tomatoe", "tomatoes", "tomota")] <- "tomato"
		x[x %in% c("peppet", "pepper", "peppers", "peppr")] <- "chili pepper"
		x[x %in% c("cucmber", "cucumbe", "cucumber")] <- "cucumber"
		x[x == "okro"] <- "okra"
		x[x %in% c("onion", "onions", "local onions")] <- "onion"
		x[x %in% c("pinapple", "pineapple", "poneapple")] <- "pineapple"
		x[x %in% c("pumkin", "pumpkin", "pumpkins", "pumppkin", "punkin")] <- "pumpkin"
		x[x == "rices"] <- "rice"
		x[x == "pawpaw"] <- "papaya"
		x[x == "kola"] <- "kola nut"
		x[x %in% c("water-melon", "watermelon")] <- "watermelon"
		x[x %in% c("water-grain", "water-grains", "water-green", "water-greens", "watergreen")] <- "waterleaf"
		x[x %in% c("palava sauce", "palava sorce", "plava-suace", "greens")] <- "vegetable"
		x[x %in% c("other non-legume crop (specify)", "other non-legume crop")] <- "unknown"
		x[x %in% c("principle crop", "butterfly", "price", "na", "crop", "n", "none", "")] <- NA
		x
	}

	# general.csv: household geography and interview date
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = r1$country,
		adm1 = ifelse(r1$action_site %in% c("Sannoyea", "Jorquelleh"), "Bong", "Lofa"),
		adm2 = carobiner::fix_name(r1$action_site, "title"),
		location = r1$location,
		# longitude and latitude are swapped, and have the wrong sign
		src_lon = -r1$homestead_latitude,
		src_lat = -r1$homestead_longitude,
		elevation = r1$homestead_altitude,
		# rounded to 0.1 degree
		geo_uncertainty = 8000,
		geo_source = NA_character_,
		interview_date = sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd),
		survey_year = r1$date_interview_yyyy
	)
	d1$src_lon[d1$location == "Dukorta"] <- -10.3

	# the coordinates by village, that is, those of most of its households.
	# Gbaota has no latitude; 7.0 is that of the other villages in the same district
	villages <- data.frame(
		location = c("Borkeza", "Duncan Village", "Dukorta", "Far-East", "Gbaota", "Gbogbota", "Jarkpa-ta", "Kalama-ta", "Karpie", "Kpakamin", "Layemah", "Loma-ta", "Raymond", "Sandia", "Tolomai", "Ziggida"),
		longitude = c(-9.6, -9.5, -10.3, -9.5, -9.6, -9.4, -10, -9.7, -10.3, -10.3, -10, -10.1, -9.7, -10.3, -9.6, -9.5),
		latitude = c(8, 7.1, 8.3, 7, 7, 7, 7.2, 8.2, 8.5, 8.5, 7.2, 7, 8.2, 8.3, 6.9, 8.1)
	)
	d1 <- merge(d1, villages, by = "location", all.x = TRUE)
	d1$geo_from_source <- (d1$src_lon == d1$longitude) & (d1$src_lat == d1$latitude)
	d1$geo_from_source[is.na(d1$geo_from_source)] <- FALSE
	d1$geo_uncertainty[!d1$geo_from_source] <- 15000
	d1$geo_source[!d1$geo_from_source] <- "coordinates of the other households of the village or district in this dataset"
	d1$src_lon <- d1$src_lat <- NULL

	# a_demographic.csv
	d2 <- data.frame(
		hhid = as.character(r2$farm_id),
		sex = carobiner::replace_values(trimws(tolower(r2$gender)), c("f", "m"), c("female", "male"), must_have = FALSE),
		hh_adult_men = as.integer(r2$adults_male),
		hh_adult_women = as.integer(r2$adults_female),
		hh_child_18 = as.integer(r2$children_male) + as.integer(r2$children_female),
		age = as.numeric(r2$age),
		education = trimws(tolower(r2$highest_education_level)),
		cooperative_member = r2$anyone_affiliated_community_organisation == "y"
	)
	# nine respondents have zero age
	d2$age[d2$age == 0] <- NA
	d2$hh_size <- d2$hh_adult_men + d2$hh_adult_women + d2$hh_child_18
	d2$hh_size[d2$hh_size == 0] <- NA

	# b_income.csv
	assets <- tolower(trimws(cbind(r3$most_expensive_good_hh_1, r3$most_expensive_good_hh_2)))
	assets[assets %in% c("matress", "mattr")] <- "mattress"
	assets[assets %in% c("cellphone", "cell phone")] <- "mobile phone"
	assets[assets %in% c("motorbike", "motercycle", "bikes")] <- "motorcycle"
	assets[assets == "bycycle"] <- "bicycle"
	assets[assets %in% c("tv", "tv set")] <- "television"
	assets[assets %in% c("floormat", "flow mat")] <- "floor mat"
	assets[assets == "zince"] <- "zinc"
	d3 <- data.frame(
		hhid = r3$farm_id,
		hh_income_source = apply(tolower(trimws(cbind(r3$main_source_income, r3$off_farm_income_generating_activities))), 1, \(x) paste(unique(na.omit(x)), collapse=";")),
		farm_income_share = r3$portion_income_farming_and_off_farming,
		hh_assets = apply(assets, 1, \(x) paste(unique(na.omit(x)), collapse=";"))
	)
	d3$hh_assets[d3$hh_assets == ""] <- NA

	# c_labour.csv
	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		hired_labour = r4$labour_hired == "y",
		offfarm_worker = r4$work_on_other_peoples_land == "y"
	)

	# d_livestock_ownership.csv -> long table (exclude non-livestock dogs)
	d5 <- data.frame(
		hhid = as.character(r5$farm_id),
		animal = trimws(tolower(r5$livestock)),
		heads = as.numeric(r5$number_owned)
	)
	d5$animal[grepl("^goats?$", d5$animal)] <- "goat"
	d5$animal[grepl("^ducks?$", d5$animal)] <- "duck"
	d5$animal[grepl("^pigs?$", d5$animal)] <- "pig"
	d5$animal[grepl("^rabbits?$", d5$animal)] <- "rabbit"
	d5$animal[grepl("guinea fowls?", d5$animal)] <- "guinea fowl"
	d5$animal[grepl("^dogs?$", d5$animal)] <- NA
	dlong <- d5[!is.na(d5$animal) & !is.na(d5$heads), ]
	dlong <- aggregate(heads ~ hhid + animal, data = dlong, FUN = sum)

	# e1_e2_land_use.csv
	d6 <- data.frame(
		hhid = as.character(r6$farm_id),
		cropland = as.numeric(r6$cropping_area_available_ha),
		n_fields = r6$number_of_fields,
		years_fallow = as.numeric(r6$years_left_fallow)
	)

	# 0.5 for one household
	d6$n_fields <- as.integer(d6$n_fields)
	d6$n_fields[d6$n_fields == 0] <- NA
	d6$cropland[d6$cropland == 0] <- NA

	# e4_e6_land_use.csv
	d8 <- data.frame(
		hhid = r8$farm_id,
		plantation_area = r8$land_owned_with_plantation_trees_ha,
		grazing_access = r8$access_to_pastures_for_grazing == "y",
		woodlot_access = r8$access_to_wood_lots_forest == "y"
	)

	# e3_land_use.csv: "_" joins intercrops within a season, ";" joins sequential seasons, "#" joins multiple rotations
	d7s <- data.frame(
		hhid = as.character(r7$farm_id),
		rotation = trimws(as.character(r7$rotation)),
		season_ord = as.integer(gsub("[^0-9]", "", r7$season)),
		step = apply(r7[, c("principle_crop", "second_crop", "third_crop")], 1, function(x) {
			v <- unique(na.omit(standardise_crop(x)))
			v <- v[v != "unknown"]
			if (length(v) == 0) NA_character_ else paste(v, collapse = "_")
		})
	)
	d7s <- d7s[!is.na(d7s$step), ]
	d7s <- d7s[order(d7s$hhid, d7s$rotation, d7s$season_ord), ]
	d7r <- aggregate(step ~ hhid + rotation, data = d7s, FUN = function(x) paste(x, collapse = ";"))
	d7 <- aggregate(step ~ hhid, data = d7r, FUN = function(x) paste(unique(x), collapse = "#"))
	names(d7)[2] <- "crop_rotation"

	# h1_access_to_markets.csv
	# the time has several formats, such as "45mins", "1.5hrs", "1hr 30mins"
	tm <- gsub(" |,", "", tolower(r12$time))
	# no unit
	tm[tm %in% c("15", "30", "45")] <- paste0(tm[tm %in% c("15", "30", "45")], "min")
	is_hr <- grepl("h", tm)
	hrs <- mins <- rep(0, length(tm))
	hrs[is_hr] <- as.numeric(gsub("h.*$", "", tm[is_hr]))
	has_min <- grepl("m", tm)
	mins[has_min] <- as.numeric(gsub("m.*$", "", gsub("^.*h(r|rs|our|urrs)", "", tm[has_min])))
	d12 <- data.frame(
		hhid = r12$farm_id,
		market_name = trimws(r12$market),
		market_transport = carobiner::replace_values(tolower(trimws(r12$how_f_mc_c)), c("f", "mc", "c", "v"), c("foot", "motorcycle", "car", "vehicle"), must_have = FALSE),
		# minutes
		market_timeto = ifelse(is.na(tm), NA, 60 * hrs + mins)
	)
	# for households that use more than one market, the time is to the nearest one
	d12 <- merge(
		aggregate(d12[, c("market_name", "market_transport")], d12["hhid"], \(x) paste(unique(x), collapse=";")),
		aggregate(market_timeto ~ hhid, data = d12, FUN = min), by = "hhid", all.x = TRUE
	)

	# h2_h3_access_to_markets.csv
	d13 <- data.frame(
		hhid = r13$farm_id,
		sells_at_farm = r13$sell_at_farm_gate == "y",
		sells_at_home = r13$sell_at_home == "y"
	)

	# g1_legume_utilisation.csv (total kg; converted to kg/ha after merging with field_size)
	dg1 <- data.frame(
		hhid = as.character(r10$farm_id),
		crop = standardise_crop(r10$legume_type),
		amount_sold = as.numeric(r10$amount_used_for_sale),
		amount_produced = as.numeric(r10$total_prod_most_recent_season_kg)
	)
	# zero production is a missing value
	dg1$amount_sold[dg1$amount_produced == 0] <- NA
	dg1$amount_produced[dg1$amount_produced == 0] <- NA
	dg1 <- dg1[!is.na(dg1$crop), ]
	dg1 <- aggregate(cbind(amount_sold, amount_produced) ~ hhid + crop, data = dg1, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)

	# g2_legume_utilisation.csv
	p <- trimws(tolower(r11$haulms_usage))
	p[grepl("incorporated in the soil", p)] <- "incorporated"
	p[grepl("composted", p)] <- "incorporated as compost"
	p[grepl("^burnt$", p)] <- "burned"
	p[grepl("feed for own livestock", p)] <- "fed to livestock"
	p[grepl("^give away$", p)] <- "given away"
	p[grepl("^left out on field$", p)] <- "left on field"
	p[grepl("sold to other people", p)] <- "sold"
	p[grepl("soda|soap", p)] <- "removed (other use)"
	p[grepl("throw away|thrown away|^dump$|wasted in dumpsite|^nothing$|^no use$|^unused$", p)] <- "discarded"
	dg2 <- data.frame(
		hhid = as.character(r11$farm_id),
		crop = standardise_crop(r11$legume_type),
		residue_use = p
	)
	dg2 <- dg2[!is.na(dg2$crop) & !is.na(dg2$residue_use), ]
	dg2 <- aggregate(residue_use ~ hhid + crop, data = dg2, FUN = \(x) paste(unique(x), collapse = ";"))

	# f_crop_production.csv
	yield_txt <- trimws(tolower(r9$yield))
	yield_txt[yield_txt %in% c("not ready", "not yet", "not ready yet", "not harvested yet", "not yet ready")] <- NA
	yield_txt[yield_txt == "kg"] <- NA
	yield_num <- as.numeric(gsub("[^0-9.]", "", yield_txt))
	yield_unit <- trimws(gsub("[0-9. ]", "", yield_txt))
	yield_unit[yield_unit %in% c("kf", "kh", "kgw")] <- "kg"
	yield_total <- ifelse(yield_unit == "ton", yield_num * 1000, ifelse(yield_unit == "kg", yield_num, NA_real_))

	fert_type <- tolower(trimws(r9$mineral_fert_type))
	fert_type[fert_type == "no"] <- NA
	fert_type[grepl("^npk|^nkp", fert_type)] <- "NPK"

	om_type <- tolower(trimws(r9$other_organic_input_type))
	om_type[grepl("^grass$|rotten grass|bush trash", om_type)] <- "foliage"
	om_type[grepl("chiken manure", om_type)] <- "poultry manure"
	om_type[grepl("^composts?$", om_type)] <- "compost"
	om_type[om_type == "no"] <- NA
	# "grass" entered under mineral fertilizer is organic matter
	om_type[is.na(om_type) & fert_type == "grass"] <- "foliage"
	fert_type[fert_type == "grass"] <- NA

	OM_used <- trimws(tolower(r9$animal_manure_applied)) == "y" | trimws(tolower(r9$other_organic_input)) == "y"
	fertilizer_used <- trimws(tolower(r9$mineral_fert_applied)) == "y"
	om_type[OM_used %in% TRUE & is.na(om_type)] <- "unknown"
	fert_type[fertilizer_used %in% TRUE & is.na(fert_type)] <- "unknown"
	om_type[OM_used %in% FALSE & is.na(om_type)] <- "none"
	fert_type[fertilizer_used %in% FALSE & is.na(fert_type)] <- "none"

	variety <- tolower(trimws(r9$variety))
	variety[variety %in% c("no", "n0", "mung bean", "sweet potato")] <- "none"

	pct_sold <- trimws(tolower(as.character(r9$percentage_sold)))
	pct_sold[pct_sold %in% c("1bag", "3bags", "not yet", "")] <- NA
	pct_sold <- as.numeric(pct_sold)
	pct_sold[!is.na(pct_sold) & (pct_sold < 0 | pct_sold > 100)] <- NA

	crop_raw <- trimws(tolower(r9$crop))
	flooded <- rep(NA, length(crop_raw))
	flooded[crop_raw == "rice - lowland"] <- TRUE
	flooded[crop_raw == "rice - upland"] <- FALSE

	d9 <- data.frame(
		hhid = as.character(r9$farm_id),
		crop = standardise_crop(ifelse(grepl("^rice", crop_raw), "rice", crop_raw)),
		flooded = flooded,
		intercropped = trimws(r9$sole_crop_or_intercrop) == "I",
		field_size = as.numeric(r9$area_ha),
		variety = variety,
		OM_used = OM_used,
		OM_type = om_type,
		fertilizer_used = fertilizer_used,
		fertilizer_type = fert_type,
		fertilizer_amount = ifelse(fertilizer_used, NA, 0),
		N_fertilizer = ifelse(fertilizer_used, NA, 0),
		P_fertilizer = ifelse(fertilizer_used, NA, 0),
		K_fertilizer = ifelse(fertilizer_used, NA, 0),
		crop_manager = tolower(r9$who_manages_crop),
		percentage_sold = pct_sold
	)
	d9$field_size[d9$field_size == 0] <- NA
	d9$yield <- ifelse(!is.na(d9$field_size) & d9$field_size > 0, yield_total / d9$field_size, NA_real_)
	d9 <- d9[!is.na(d9$crop), ]

	# Merge legume utilisation onto crop production rows
	d <- merge(d9, dg1, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, dg2, by = c("hhid", "crop"), all.x = TRUE)
	i <- is.na(d$yield) & !is.na(d$amount_produced) & !is.na(d$field_size) & d$field_size > 0
	d$yield[i] <- d$amount_produced[i] / d$field_size[i]
	d$yield_marketable <- ifelse(!is.na(d$amount_sold) & !is.na(d$field_size) & d$field_size > 0, d$amount_sold / d$field_size, NA_real_)
	d$amount_produced <- d$amount_sold <- NULL

	# Merge household-level tables (retain all surveyed households so long livestock hhids match)
	d <- merge(d1, d, by = "hhid", all = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)
	d <- merge(d, d8, by = "hhid", all.x = TRUE)
	d <- merge(d, d12, by = "hhid", all.x = TRUE)
	d <- merge(d, d13, by = "hhid", all.x = TRUE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("cowpea", "soybean", "groundnut", "mung bean", "common bean", "cocoa", "coffee", "sesame")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "eddo")] <- "roots"
	d$yield_part[d$crop %in% c("tomato", "chili pepper", "okra", "cucumber", "eggplant", "bitterball", "pumpkin", "banana", "plantain", "orange", "pineapple", "oil palm", "watermelon", "papaya")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "rubber"] <- "latex"
	d$yield_part[d$crop %in% c("waterleaf", "vegetable")] <- "leaves"
	d$yield_part[d$crop == "unknown"] <- "none"

	d$yield_isfresh <- TRUE
	perennial <- c("cassava", "cocoa", "coffee", "oil palm", "rubber", "banana", "plantain", "orange", "pineapple", "sugarcane")
	d$planting_date <- ifelse(is.na(d$crop) | d$crop %in% perennial, NA_character_, "2012")

	char_cols <- sapply(d, is.character)
	d[char_cols] <- lapply(d[char_cols], trimws)

	# the household is the unit of the survey
	d$trial_id <- d$hhid

	# Keep long records strictly matching hhid in wide d
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

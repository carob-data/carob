# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"N2Africa Baseline Survey 1 - Liberia, 2012

N2Africa aims to contribute to increasing biological nitrogen fixation and
productivity of grain legumes among African smallholder farmers, thereby enhancing
soil fertility, improving household nutrition and increasing income levels. This
dataset covers the Liberia baseline survey, conducted 3 October-30 November 2012
across four action sites (Foya, Jorquelleh, Sannoyea, Zorzor) in the humid warm
tropics agroecological zone."

issues <- "
	Yields in local volume/count units (bags, tins, buckets, bunches, pieces) lack kg weights and are left NA.
	One pepper record has a high yield (~5.9 t/ha) from a small (0.05 ha) plot; kept as reported.
	Non-numeric percentage_sold entries ('1bag', '3bags', 'not yet') and values outside 0-100 are set to NA.
"

notes <- "
	Source homestead_latitude and homestead_longitude are swapped and sign-flipped; corrected, with Karpie/Kpakamin assigned Foya centroid, Dukorta longitude fixed from 1.3 to -10.3, and stray/missing coords filled by location mode (geo_from_source = FALSE for replaced rows).
	Livestock ownership (d_livestock_ownership.csv, excluding dogs) is stored in the long table; 11 households with livestock had no crop rows and are retained in d with NA crop.
	NOT PROCESSED: e4_e6_land_use.csv (plantation trees/grazing access), g3_nutrition_*.csv (food availability), h2_h3_access_to_markets.csv (farm-gate selling flags), and market travel time/cost in h1.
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
		carob_completion = 75,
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
	f9  <- ff[basename(ff) == "f_crop_production.csv"]
	f10 <- ff[basename(ff) == "g1_legume_utilisation.csv"]
	f11 <- ff[basename(ff) == "g2_legume_utilisation.csv"]
	f12 <- ff[basename(ff) == "h1_access_to_markets.csv"]

	r1  <- read.csv(f1, na="")
	r2  <- read.csv(f2, na="")
	r3  <- read.csv(f3, na="")
	r4  <- read.csv(f4, na="")
	r5  <- read.csv(f5, na="")
	r6  <- read.csv(f6, na="")
	r7  <- read.csv(f7, na="")
	r9  <- read.csv(f9, na="")
	r10 <- read.csv(f10, na="")
	r11 <- read.csv(f11, na="")
	r12 <- read.csv(f12, na="")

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
		x[grepl("^eddoe?s?$", x)] <- "taro"
		x[x %in% c("ground", "ground nut", "ground nuts", "groundnu",
		           "groundnut", "groundnuts", "ground pea", "ground pean",
		           "ground peas", "peanut", "peanuts")] <- "groundnut"
		x[x %in% c("oil palm", "oilpalm", "palm")] <- "oil palm"
		x[x %in% c("sugar cane", "sugarcane")] <- "sugarcane"
		x[grepl("^oranges?$", x)] <- "orange"
		x[x %in% c("tomato", "tomatoe", "tomatoes", "tomota")] <- "tomato"
		x[x %in% c("peppet", "pepper", "peppers", "peppr")] <- "pepper"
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
	raw_lon <- -as.numeric(r1$homestead_latitude)
	raw_lat <- -as.numeric(r1$homestead_longitude)
	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		country = r1$country,
		adm2 = carobiner::fix_name(r1$action_site, "title"),
		location = carobiner::fix_name(r1$location, "title"),
		longitude = raw_lon,
		latitude = raw_lat,
		elevation = as.numeric(r1$homestead_altitude),
		interview_date = ifelse(
			!is.na(r1$date_interview_yyyy) & !is.na(r1$date_interview_mm) & !is.na(r1$date_interview_dd),
			sprintf("%04d-%02d-%02d", as.integer(r1$date_interview_yyyy), as.integer(r1$date_interview_mm), as.integer(r1$date_interview_dd)),
			ifelse(!is.na(r1$date_interview_yyyy), as.character(as.integer(r1$date_interview_yyyy)), NA_character_)
		)
	)
	# Karpie/Kpakamin rounded coordinates fall across the border; assign Foya town
	d1$latitude[d1$location %in% c("Karpie", "Kpakamin")] <- 8.35
	d1$longitude[d1$location %in% c("Karpie", "Kpakamin")] <- -10.21
	# Dukorta raw longitude 1.3 is truncated 10.3 (Foya district)
	d1$longitude[d1$location == "Dukorta"] <- -10.3
	# Use each location's modal coordinate to fix stray outliers and fill Loma-Ta NAs
	ok <- !is.na(d1$latitude) & !is.na(d1$longitude)
	m <- tapply(paste(d1$latitude, d1$longitude)[ok], d1$location[ok], function(x) names(which.max(table(x))))
	i <- d1$location %in% names(m)
	xy <- do.call(rbind, strsplit(m[d1$location[i]], " "))
	d1$latitude[i] <- as.numeric(xy[, 1])
	d1$longitude[i] <- as.numeric(xy[, 2])
	d1$geo_from_source <- !is.na(raw_lat) & !is.na(raw_lon) &
		abs(d1$latitude - raw_lat) < 1e-6 & abs(d1$longitude - raw_lon) < 1e-6

	# a_demographic.csv
	d2 <- data.frame(
		hhid = as.character(r2$farm_id),
		sex = carobiner::replace_values(trimws(tolower(r2$gender)), c("f", "m"), c("female", "male"), must_have = FALSE),
		hh_adult_men = as.integer(r2$adults_male),
		hh_adult_women = as.integer(r2$adults_female),
		hh_child_18 = as.integer(r2$children_male) + as.integer(r2$children_female),
		age = as.numeric(r2$age),
		education = trimws(tolower(r2$highest_education_level))
	)
	d2$hh_size <- d2$hh_adult_men + d2$hh_adult_women + d2$hh_child_18

	# b_income.csv
	d3 <- data.frame(
		hhid = as.character(r3$farm_id),
		hh_income_source = trimws(tolower(r3$main_source_income))
	)

	# c_labour.csv
	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		hired_labour = trimws(tolower(r4$labour_hired)) == "y"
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
		n_fields = as.integer(r6$number_of_individual_fields),
		years_fallow = as.numeric(r6$years_left_fallow)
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
	d12 <- data.frame(
		hhid = as.character(r12$farm_id),
		market_type = carobiner::replace_values(
			trimws(toupper(r12$how_f_mc_c)),
			c("MC", "C", "F", "V"),
			c("market centre", "cooperative", "farmer group", "village market"),
			must_have = FALSE
		)
	)
	d12$market_type[!d12$market_type %in% c("market centre", "cooperative", "farmer group", "village market")] <- "unknown"
	d12 <- aggregate(market_type ~ hhid, data = d12, FUN = function(x) paste(unique(x), collapse = ";"))

	# g1_legume_utilisation.csv (total kg; converted to kg/ha after merging with field_size)
	dg1 <- data.frame(
		hhid = as.character(r10$farm_id),
		crop = standardise_crop(r10$legume_type),
		amount_sold = as.numeric(r10$amount_used_for_sale),
		amount_produced = as.numeric(r10$total_prod_most_recent_season_kg)
	)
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
		previous_crop_residue_management = p
	)
	dg2 <- dg2[!is.na(dg2$crop) & !is.na(dg2$previous_crop_residue_management), ]
	dg2 <- aggregate(previous_crop_residue_management ~ hhid + crop, data = dg2, FUN = function(x) paste(unique(x), collapse = "; "))

	# f_crop_production.csv
	yield_txt <- trimws(tolower(r9$yield))
	yield_txt[yield_txt %in% c("not ready", "not yet", "not ready yet", "not harvested yet", "not yet ready")] <- NA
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
		percentage_sold = pct_sold
	)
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
	d <- merge(d, d12, by = "hhid", all.x = TRUE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("cowpea", "soybean", "groundnut", "mung bean", "common bean", "cocoa", "coffee", "sesame")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "taro")] <- "roots"
	d$yield_part[d$crop %in% c("tomato", "pepper", "okra", "cucumber", "eggplant", "bitterball", "pumpkin", "banana", "plantain", "orange", "pineapple", "oil palm", "watermelon", "papaya")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "rubber"] <- "latex"
	d$yield_part[d$crop %in% c("waterleaf", "vegetable")] <- "leaves"
	d$yield_part[d$crop == "unknown"] <- "none"

	d$yield_isfresh <- TRUE
	perennial <- c("cocoa", "coffee", "oil palm", "rubber", "banana", "plantain", "orange", "pineapple", "sugarcane")
	d$planting_date <- ifelse(is.na(d$crop) | d$crop %in% perennial, NA_character_, "2012")

	char_cols <- sapply(d, is.character)
	d[char_cols] <- lapply(d[char_cols], trimws)

	d <- unique(d)
	d$trial_id <- as.character(seq_len(nrow(d)))

	# Keep long records strictly matching hhid in wide d
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Areas are only given in whole hectares. The area is 0 for about 74% of the crop records
# (1,105 of 1,487 and 1,252 of 1,686 in the two seasons), and the harvest does not increase with the area.
# There are no usable yields or rates per ha.

## NEW VARIABLES
# (none)

carob_script <- function(path) {

"
HumidTropic Baseline and Impact assessment of CIALCA project in Rwanda

IITA is implementing a baseline survey of Humid Tropic program in Rwanda, Congo and Burundi. The survey will serve not only as the baseline against which the HumidTropic program could be evaluated but will also serve as avenue to evaluate the impact of CIALCA project implemented since 2006 in the same area. The idea is to go back to some of the farmers that were interviewed in 2006 and see changes that have happened in their agricultural livelihoods and wellbeing after about 8 years of CIALCA implementation. 

The objectives of this activity were: (1) to insure that the households surveyed in 2006 are still living in their respective villages and are available for the survey in preparation. (2) To identify a group of about 12 farmers that are supposed to know CIALCA technologies so that they participate in Focus Group Discussions to be organised at the village level.
"

issues <- "
	Do not use dataset JSON coverage point; georeference is district centroid only.
	input_use.csv season unlabeled (not coded as long rains); confirm Rwanda season A/B.
	Area missing on most rows so yield often NA despite harvest kg; extreme yields kept as recorded.
	Compost quantity reaches 900000 kg/plot; OM_amount per ha extreme where area is small.
	Percent_area not used to split intercrop area (values include 0, 100, 1000).
	Citation without DOI: Dontsop-Nguezet et al., Food and Energy Security, 2020; publication left NA.
"

notes <- "
	HumidTropics / CIALCA household baseline, Rwanda. Plot files read as latin1.
	Production from input_use.csv (no season label) and input_short_rainy_season.csv (season short rains).
	Country code 3 is Rwanda. Empty crop-roster rows (no area, harvest, fertilizer, OM, or seed) dropped.
	crop_area_ha / Crops_area of 0 treated as not recorded. Yield = harvest kg / field_size when area > 0.
	Where both dry and fresh harvests are > 0, yield uses dry kg and yield_isfresh is FALSE.
	DAP 18% N / 20.1% P, urea 46% N, MAP 11% N / 26.9% P. NPK grade unknown so nutrients NA.
	Animal manure -> farmyard manure; Crop residues -> crop residue; Compost -> compost.
	Place names from household_identifies.csv (modal cleaned name per village code).
	District centroids used for coordinates (geo_from_source = FALSE). HH_type -> farmer_gender.
	Not processed: Decision-maker, seed cost, hired labour cost (currency unstated), fertilizer specify-fields.
	Not processed: Pesticide/herbicide quantities (unit is kg or litres with no product name).
	Not processed: crop_harvestd_utilizatn.csv (household disposal/sales; would double-count).
	Not processed: agricultural_activities, asset_roaster*, comments, communal_property_resources, credit_source.
	Not processed: fruit_beverages, household_diseases, improved_crop_management, improved_crop_varieties, ipm.
	Not processed: land_use_management*, livestock_products, market_access, meat_animalproducts, month_food_scarcity.
	Not processed: nonfood_items*, other_income, other_livestock, others, platform_type, staple_food.
	Not processed: utilzationshortrainyseason, vegetable_fat_others, warrantage_use, and all *_metadata.csv files.
"

	uri <- "doi:10.25502/avx4-zj82/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "HumidTropics; CIALCA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 50
	)

	na_str <- c("", "NA", "N/A")
	f1 <- ff[basename(ff) == "input_use.csv"]
	f2 <- ff[basename(ff) == "input_short_rainy_season.csv"]
	f3 <- ff[basename(ff) == "household_identifies.csv"]
	f4 <- ff[basename(ff) == "hh_compostion_characteristic.csv"]
	f5 <- ff[basename(ff) == "livestock_ownership.csv"]

	# Main-season plot module (no season name) and short-rains plot module
	r1 <- read.csv(f1, na.strings = na_str, fileEncoding = "latin1")
	r2 <- read.csv(f2, na.strings = na_str, fileEncoding = "latin1")
	# Household place-name lookup and demographics
	r3 <- read.csv(f3, na.strings = na_str, fileEncoding = "latin1")
	r4 <- read.csv(f4, na.strings = na_str, fileEncoding = "latin1")
	r5 <- read.csv(f5, na.strings = na_str, fileEncoding = "latin1")

	pos <- function(x) {
		x <- as.numeric(x)
		!is.na(x) & x > 0
	}

	# Stack the two season modules into one plot table
	u <- data.frame(
		hhid = as.character(r1$HHID),
		vcode = as.character(r1$Village_Sun_colline),
		parcel = as.character(r1$Parcl_id),
		plt = as.character(r1$Plt_id),
		crop_raw = r1$crops_grown,
		area = as.numeric(r1$crop_area_ha),
		system = r1$Cropping_system,
		variety_raw = r1$Crop_variety,
		seed_own = as.numeric(r1$Qty_seed_own_kg),
		seed_buy = as.numeric(r1$Qty_seed_purchs_kg),
		fert1 = r1$Inorg_fert1_used,
		q1 = as.numeric(r1$Qty_fert_kg),
		fert2 = r1$Inorg_fert2_used,
		q2 = as.numeric(r1$Qty_fert2_used),
		om = r1$organic_input_type,
		omq = as.numeric(r1$Qty_organic_input_used_kg),
		pest = as.numeric(r1$Qty_pesticdes),
		herb = as.numeric(r1$Qty_herb),
		stress_raw = r1$Strs_pest_disease,
		residue = r1$Use_crop_residue,
		dry = as.numeric(r1$T_harvst_dry),
		fresh = as.numeric(r1$T_harvst_fresh),
		season = NA_character_
	)
	s <- data.frame(
		hhid = as.character(r2$HHID),
		vcode = as.character(r2$Village_Sun_colline),
		parcel = as.character(r2$parcell_id),
		plt = as.character(r2$plott_id),
		crop_raw = r2$crops_grwn,
		area = as.numeric(r2$Crops_area),
		system = r2$Cropn_systm,
		variety_raw = r2$Crop_varieties,
		seed_own = as.numeric(r2$Qty_seed_ownd),
		seed_buy = as.numeric(r2$Qty_seed_purchsd),
		fert1 = r2$inorganc_fert1_type,
		q1 = as.numeric(r2$Qty_fert1_use),
		fert2 = r2$inorganic_fert2_typ,
		q2 = as.numeric(r2$Qty_fert2_use),
		om = r2$organic_inpt_type,
		omq = as.numeric(r2$Qty_organic_inpt_use),
		pest = as.numeric(r2$Qty_pestcde),
		herb = as.numeric(r2$Qty_herbcdes),
		stress_raw = r2$stres_pest_disease,
		residue = r2$crop_residue,
		dry = as.numeric(r2$T_harvt_dry),
		fresh = as.numeric(r2$T_harvt_fresh),
		season = "short rains"
	)
	r <- rbind(u, s)
	r <- r[pos(r$area) | pos(r$dry) | pos(r$fresh) | pos(r$q1) | pos(r$q2) | pos(r$omq) |
		pos(r$seed_own) | pos(r$seed_buy), ]

	canon_dist <- function(x) {
		y <- tolower(trimws(x))
		y <- chartr("\u00e4\u00e0\u00e1\u00e2\u00e3\u00e5\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00fd\u00f1\u00e7",
			"aaaaaaeeeeiiiiooooouuuuync", y)
		y <- gsub("[^a-z]", "", y)
		out <- rep(NA_character_, length(y))
		out[y %in% c("bugesera", "bugesesra", "bugrsera", "bugsera")] <- "Bugesera"
		out[y == "gatsibo"] <- "Gatsibo"
		out[y %in% c("karongi", "karong")] <- "Karongi"
		out[y == "kayonza"] <- "Kayonza"
		out[y == "kirehe"] <- "Kirehe"
		out[y == "nyabihu"] <- "Nyabihu"
		out[y == "nyagatare"] <- "Nyagatare"
		out[y == "rubavu"] <- "Rubavu"
		out
	}
	mode_name <- function(x) {
		x <- x[!is.na(x) & x != ""]
		if (!length(x)) return(NA_character_)
		names(sort(table(x), decreasing = TRUE))[1]
	}
	place <- trimws(r3$SectorGroupmentZone)
	place[grepl("^[0-9]+$", place)] <- NA
	vill <- trimws(r3$VillageSun_colline)
	vill[grepl("^[0-9]+$", vill)] <- NA
	id <- data.frame(
		vcode = as.character(r3$Village_Sun_colline),
		adm2 = canon_dist(r3$DistrictCefferieCommune),
		adm3 = carobiner::fix_name(place, "title"),
		location = carobiner::fix_name(vill, "title")
	)
	id$adm3[is.na(place)] <- NA
	id$location[is.na(vill)] <- NA
	lk <- aggregate(cbind(adm2, adm3, location) ~ vcode, id, mode_name)

	map_crop <- function(x) {
		key <- tolower(trimws(x))
		m <- c(
			"banana" = "banana", "sweet banana" = "banana", "beans" = "common bean",
			"cabbage" = "cabbage", "carrots" = "carrot", "cassava" = "cassava",
			"chilies" = "chili pepper", "coffee" = "coffee", "cotton" = "cotton",
			"fodder" = "forage crop", "gardamon" = "cardamom", "groundnuts" = "groundnut",
			"irish potatoes" = "potato", "kale" = "kale", "maize" = "maize",
			"millet" = "millet", "other green leafy vegetables" = "vegetable",
			"others" = NA_character_, "pigeon peas" = "pigeon pea", "pineapple" = "pineapple",
			"rice" = "rice", "sorghum" = "sorghum", "soyabean" = "soybean",
			"sweet potatoes" = "sweetpotato", "timber" = "timber", "tomatoes" = "tomato",
			"wheat" = "wheat", "yam" = "yam", "eggplants" = "eggplant"
		)
		out <- unname(m[key])
		out[is.na(key)] <- NA_character_
		out
	}
	parts <- c(
		"banana" = "fruit", "common bean" = "seed", "cabbage" = "leaves", "carrot" = "roots",
		"cassava" = "roots", "chili pepper" = "fruit", "coffee" = "seed",
		"forage crop" = "aboveground biomass", "cardamom" = "seed", "groundnut" = "seed",
		"potato" = "tubers", "kale" = "leaves", "maize" = "grain", "millet" = "grain",
		"vegetable" = "leaves", "pigeon pea" = "seed", "pineapple" = "fruit",
		"rice" = "grain", "sorghum" = "grain", "soybean" = "seed", "sweetpotato" = "roots",
		"timber" = "wood", "tomato" = "fruit", "wheat" = "grain", "yam" = "tubers",
		"eggplant" = "fruit", "cotton" = "lint"
	)
	stress_map <- c(
		"Diseases" = "disease", "Drought" = "drought", "Insects pest" = "pests",
		"Insect pests" = "pests", "Low soil fertility" = "nutrient deficiency",
		"No stress" = "none", "Others" = "other", "Other, specify" = "other",
		"Rodents" = "rodents", "Water logging" = "excess water"
	)
	res_map <- function(x) {
		x <- trimws(as.character(x))
		out <- rep(NA_character_, length(x))
		out[x == "Left on the field for grazing animals"] <- "grazed"
		out[x == "Left on the field to decompose"] <- "left to decompose"
		out[x == "Removed from field to use as cooking fuel"] <- "fuel"
		out[x == "Removed from the field and fed to animal"] <- "fed to animals"
		out[x == "Removed from the field and put in compost"] <- "composted"
		out[x == "Sold"] <- "sold"
		out[grepl("^other", x, ignore.case = TRUE)] <- "other"
		out
	}

	fert_kg <- function(type, qty) {
		type <- trimws(as.character(type))
		qty[is.na(qty)] <- 0
		n <- rep(0, length(type)); p <- n; k <- n
		is_dap <- !is.na(type) & type == "Diammonium phosphate(DAP)"
		is_urea <- !is.na(type) & type == "UREA"
		is_map <- !is.na(type) & type == "MonoAmmonium phosphate(MAP)"
		is_none <- is.na(type) | type == "No fertilizer"
		unclear <- (!is_dap & !is_urea & !is_map & !is_none & qty > 0) |
			(!is.na(type) & type == "No fertilizer" & qty > 0)
		n[unclear] <- NA; p[unclear] <- NA; k[unclear] <- NA
		n[is_dap] <- qty[is_dap] * 0.18; p[is_dap] <- qty[is_dap] * 0.201
		n[is_urea] <- qty[is_urea] * 0.46
		n[is_map] <- qty[is_map] * 0.11; p[is_map] <- qty[is_map] * 0.269
		list(n = n, p = p, k = k)
	}
	fert_lab <- function(type, qty) {
		type <- trimws(as.character(type))
		qty_pos <- !is.na(qty) & qty > 0
		out <- rep(NA_character_, length(type))
		out[!is.na(type) & type == "Diammonium phosphate(DAP)" & qty_pos] <- "DAP"
		out[!is.na(type) & type == "UREA" & qty_pos] <- "urea"
		out[!is.na(type) & type == "MonoAmmonium phosphate(MAP)" & qty_pos] <- "MAP"
		out[!is.na(type) & type == "NPK" & qty_pos] <- "NPK"
		out[!is.na(type) & type == "Others" & qty_pos] <- "unknown"
		out[!is.na(type) & type == "No fertilizer" & qty_pos] <- "unknown"
		out
	}

	crop <- map_crop(r$crop_raw)
	variety <- rep(NA_character_, nrow(r))
	variety[tolower(trimws(r$crop_raw)) == "sweet banana"] <- "sweet banana"
	vtype <- tolower(trimws(r$variety_raw))
	vtype[vtype == ""] <- NA

	area <- r$area
	area[is.na(area) | area <= 0] <- NA

	a <- fert_kg(r$fert1, r$q1)
	b <- fert_kg(r$fert2, r$q2)
	to_ha <- function(kg, area) {
		out <- rep(NA_real_, length(kg))
		out[!is.na(kg) & kg == 0] <- 0
		ok <- !is.na(kg) & kg != 0 & !is.na(area)
		out[ok] <- kg[ok] / area[ok]
		out
	}
	lab1 <- fert_lab(r$fert1, r$q1)
	lab2 <- fert_lab(r$fert2, r$q2)
	fertilizer_type <- paste(lab1, lab2, sep = "; ")
	fertilizer_type[is.na(lab1) & is.na(lab2)] <- "none"
	fertilizer_type[is.na(lab1) & !is.na(lab2)] <- lab2[is.na(lab1) & !is.na(lab2)]
	fertilizer_type[!is.na(lab1) & is.na(lab2)] <- lab1[!is.na(lab1) & is.na(lab2)]

	om_src <- trimws(as.character(r$om))
	om_mapped <- rep(NA_character_, nrow(r))
	om_mapped[om_src == "Animal manure"] <- "farmyard manure"
	om_mapped[om_src == "Compost"] <- "compost"
	om_mapped[om_src == "Crop residues"] <- "crop residue"
	om_mapped[om_src %in% c("Others", "Household refuse")] <- "unknown"
	use_om <- !is.na(r$omq) & r$omq > 0 & !(om_src %in% c("Natural fallow", "Improved fallow"))
	om_type <- ifelse(use_om, om_mapped, NA_character_)
	om_type[use_om & is.na(om_type)] <- "unknown"

	seed_kg <- rowSums(cbind(r$seed_own, r$seed_buy), na.rm = TRUE)
	seed_kg[is.na(r$seed_own) & is.na(r$seed_buy)] <- NA
	seed_rate <- ifelse(!is.na(seed_kg) & seed_kg > 0 & !is.na(area), seed_kg / area, NA_real_)

	sys <- trimws(r$system)
	intercrop_type <- ifelse(sys == "Intercropping", "mixed", NA_character_)

	use_dry <- !is.na(r$dry) & r$dry > 0
	only_fresh <- !is.na(r$fresh) & r$fresh > 0 & !use_dry
	yield <- rep(NA_real_, nrow(r))
	yield[use_dry] <- r$dry[use_dry] / area[use_dry]
	yield[only_fresh] <- r$fresh[only_fresh] / area[only_fresh]
	yield_isfresh <- rep(NA, nrow(r))
	yield_isfresh[use_dry & !is.na(yield)] <- FALSE
	yield_isfresh[only_fresh & !is.na(yield)] <- TRUE

	d <- data.frame(
		hhid = r$hhid,
		trial_id = ifelse(is.na(r$season), paste0(r$hhid, "_M"), paste0(r$hhid, "_S")),
		plot_id = paste(r$parcel, r$plt, sep = "-"),
		country = "Rwanda",
		season = r$season,
		crop = crop,
		variety = variety,
		variety_type = vtype,
		field_size = area,
		intercrop_type = intercrop_type,
		fertilizer_type = fertilizer_type,
		N_fertilizer = to_ha(a$n + b$n, area),
		P_fertilizer = to_ha(a$p + b$p, area),
		K_fertilizer = to_ha(a$k + b$k, area),
		OM_used = use_om,
		OM_type = om_type,
		OM_amount = to_ha(ifelse(use_om, r$omq, 0), area),
		seed_rate = seed_rate,
		herbicide_used = ifelse(!is.na(r$herb), r$herb > 0, NA),
		biocide_used = ifelse(!is.na(r$pest), r$pest > 0, NA),
		stress = unname(stress_map[trimws(r$stress_raw)]),
		previous_crop_residue_management = res_map(r$residue),
		yield = yield,
		yield_part = unname(parts[crop]),
		yield_isfresh = yield_isfresh,
		vcode = r$vcode
	)
	d$yield_part[is.na(d$crop)] <- NA
	d$OM_amount[!use_om] <- 0
	d$OM_amount[use_om & is.na(area)] <- NA

	d <- merge(d, lk, by = "vcode", all.x = TRUE)
	d$vcode <- NULL
	east <- c("Bugesera", "Gatsibo", "Kayonza", "Kirehe", "Nyagatare")
	west <- c("Karongi", "Nyabihu", "Rubavu")
	d$adm1 <- NA_character_
	d$adm1[d$adm2 %in% east] <- "Iburasirazuba"
	d$adm1[d$adm2 %in% west] <- "Iburengerazuba"

	rgeo <- data.frame(
		adm2 = c("Bugesera", "Gatsibo", "Kayonza", "Kirehe", "Nyagatare", "Karongi", "Nyabihu", "Rubavu"),
		latitude = c(-2.230, -1.590, -1.850, -2.260, -1.300, -2.070, -1.650, -1.680),
		longitude = c(30.150, 30.450, 30.650, 30.720, 30.330, 29.380, 29.510, 29.330)
	)
	d <- merge(d, rgeo, by = "adm2", all.x = TRUE)
	# Households without a matched district use Rwanda country centroid
	miss_geo <- is.na(d$latitude) | is.na(d$longitude)
	d$latitude[miss_geo] <- -1.9403
	d$longitude[miss_geo] <- 29.8739
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- ifelse(miss_geo, 100000, 20000)
	d$geo_source <- ifelse(miss_geo, "country centroid", "GADM district centroid")

	hh_type <- tolower(trimws(r4$HH_type))
	gend <- rep(NA_character_, length(hh_type))
	gend[grepl("female", hh_type)] <- "female"
	gend[grepl("male headed", hh_type) & !grepl("female", hh_type)] <- "male"
	farm <- as.numeric(r4$Farmsize)
	farm[!is.na(farm) & farm > 100] <- NA_real_
	hg <- data.frame(hhid = as.character(r4$HHID), farmer_gender = gend, farmland = farm)
	hg <- hg[!duplicated(hg$hhid), ]
	d <- merge(d, hg, by = "hhid", all.x = TRUE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- as.character(d$trial_id)
	d <- unique(d)

	# Livestock long table
	anim_map <- c(
		"cattle" = "cattle", "goats" = "goat", "donkeys" = "donkey", "horses" = "horse",
		"sheep" = "sheep", "pigs" = "pig", "guinea pigs" = "guinea pig", "rabbits" = "rabbit",
		"chicken" = "chicken", "turkeys" = "turkey", "ducks" = "duck",
		"guinea fowls" = "guinea fowl", "geese" = "goose", "pigeons" = "pigeon"
	)
	liv_id <- tolower(trimws(r5$Livestock_id))
	k5 <- !is.na(r5$HHID) & liv_id %in% names(anim_map)
	dlong <- data.frame(
		hhid = as.character(r5$HHID[k5]),
		animal = unname(anim_map[liv_id[k5]]),
		heads = as.numeric(r5$T_owned_now[k5])
	)
	dlong <- dlong[!is.na(dlong$heads) & dlong$heads > 0 & dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

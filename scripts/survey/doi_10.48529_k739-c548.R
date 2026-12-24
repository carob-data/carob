# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Ethiopia: Socioeconomic Survey 2018-2019"

issues <- "
	NPK and NPS fertilizer grades are approximated (20-20-20 NPK and 20-20-0-4 NPS); rates > 300 kg/ha for N, P, or K are set to NA.
	Negative seed quantities (11 rows, -50 to -500 kg) are set to NA; extreme seed_rate values from tiny plot areas are kept as reported.
	Crop-cut weights (4m x 4m = 16 m2, multiplied by 625) are available for a subset of plots (3,557 of 16,913 rows).
"

notes <- "
	Household GPS coordinates are offset by LSMS-ISA anonymization (geo_uncertainty = 5000 m, geo_from_source = TRUE).
	Crop-cut fresh weight (sccq03 * 625) is mapped to yield and dry weight (sccq04 * 625) to yield_dry; yield_moisture is computed where both are positive and dry <= fresh.
	NOT PROCESSED: Other LSMS-ISA Wave 4 household, livestock, labour, and post-harvest self-reported modules (sect1, sect2, sect5-sect8, sect9b-sect14).
"

	uri <- "doi:10.48529/k739-c548"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		publication = NA,
		carob_contributor = "Robert Hijmans",
		data_organization = "ESS;WB",
		data_citation = "Central Statistics Agency of Ethiopia . (2020). Socioeconomic Survey 2018-2019 [Data set]. World Bank, Development Data Group. https://doi.org/10.48529/K739-C548",
		carob_date = "2025-05-14",
		carob_effort = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 40
	)

	fhhgeo <- ff[basename(ff) == "ETH_HouseholdGeovariables_Y4.csv"]
	fscpp <- ff[basename(ff) == "sect_cover_pp_w4.csv"]
	fs3pp <- ff[basename(ff) == "sect3_pp_w4.csv"]
	fs4pp <- ff[basename(ff) == "sect4_pp_w4.csv"]
	fs9app <- ff[basename(ff) == "sect9a_pp_w4.csv"]

	hhgeo <- read.csv(fhhgeo, colClasses = "character")
	scpp <- read.csv(fscpp, colClasses = "character")
	s3pp <- read.csv(fs3pp, colClasses = "character")
	s4pp <- read.csv(fs4pp, colClasses = "character")
	s9app <- read.csv(fs9app, colClasses = "character")

	geo <- data.frame(
		hhid = hhgeo$household_id,
		ea_id = hhgeo$ea_id,
		longitude = as.numeric(hhgeo$lon_mod),
		latitude = as.numeric(hhgeo$lat_mod)
	)

	adm1_names <- c("Tigray", "Afar", "Amhara", "Oromia", "Somali", "Benshangul-Gumaz", "Southern Nations, Nationalities", NA, NA, NA, NA, "Gambela Peoples", "Harari People", "Addis Ababa", "Dire Dawa")
	dcpp <- data.frame(
		holder_id = scpp$holder_id,
		hhid = scpp$household_id,
		ea_id = scpp$ea_id,
		adm1 = adm1_names[as.integer(scpp$saq01)]
	)

	area_ha <- as.numeric(s3pp$s3q08) / 10000
	area_ha[!is.na(area_ha) & area_ha <= 0] <- NA
	famnt <- data.frame(
		urea = as.numeric(s3pp$s3q21a),
		dap = as.numeric(s3pp$s3q22a),
		nps = as.numeric(s3pp$s3q23a),
		npk = as.numeric(s3pp$s3q24a)
	)
	famnt[is.na(famnt)] <- 0
	d3pp <- data.frame(
		holder_id = s3pp$holder_id,
		hhid = s3pp$household_id,
		parcel_id = s3pp$parcel_id,
		field_id = s3pp$field_id,
		ea_id = s3pp$ea_id,
		field_size = area_ha,
		irrigated = ifelse(s3pp$s3q17 == "", NA, s3pp$s3q17 == "1. YES"),
		N_fertilizer = colSums(t(famnt) * c(0.46, 0.18, 0.20, 0.20)) / area_ha,
		P_fertilizer = colSums(t(famnt) * c(0, 0.201, 0.20, 0.20)) / area_ha,
		K_fertilizer = colSums(t(famnt) * c(0, 0, 0, 0.20)) / area_ha,
		S_fertilizer = colSums(t(famnt) * c(0, 0, 0.04, 0)) / area_ha,
		OM_used = ifelse(s3pp$s3q25 == "", NA, s3pp$s3q25 == "1. YES")
	)
	i <- which((d3pp$N_fertilizer > 300) | (d3pp$P_fertilizer > 300) | (d3pp$K_fertilizer > 300))
	d3pp$N_fertilizer[i] <- d3pp$P_fertilizer[i] <- d3pp$K_fertilizer[i] <- d3pp$S_fertilizer[i] <- NA

	crop_from <- c(
		"amboshika", "apples", "avocados", "bananas", "beer root", "cardamon", "chat", "chick peas",
		"chilies", "field peas", "gibto", "ground nuts", "haricot beans", "horse beans", "lentils",
		"lineseed", "mung bean/ masho", "nueg", "pinapples", "potatoes", "pumpkins", "green pepper",
		"red pepper", "rape seed", "red kideny beans", "soya beans", "sugar cane", "sweet potato",
		"tomatoes", "lemons", "mandarins", "mangos", "oranges", "other cereal", "other fruits",
		"other pulses", "other root c", "other vegetable", "other oil seed", "gishita", "godere",
		"kazmir", "shiferaw", "white cumin", "sacred basil", "grazing land", "temporary gr",
		"other land", "other spices"
	)
	crop_to <- c(
		"erect prickly pear", "apple", "avocado", "banana", "beetroot", "cardamom", "khat", "chickpea",
		"chili pepper", "pea", "white lupin", "groundnut", "green bean", "faba bean", "lentil",
		"flax", "mung bean", "noug", "pineapple", "potato", "pumpkin", "bell pepper",
		"chili pepper", "rapeseed", "kidney bean", "soybean", "sugarcane", "sweetpotato",
		"tomato", "lemon", "mandarin", "mango", "orange", "cereal", "fruit",
		"pulse", "root", "vegetable", "oilseed", "soursop", "taro",
		"white sapote", "moringa", "zira", "ethiopian basil", "pasture", "pasture",
		"unknown", "spices"
	)

	seed_kg <- as.numeric(s4pp$s4q11a)
	seed_kg[!is.na(seed_kg) & seed_kg < 0] <- NA
	plant_month <- gsub("pwagume", "9", carobiner::eng_months_to_nr(gsub("^\\d+\\.\\s*", "", s4pp$s4q13a)))
	pm_num <- ifelse(plant_month == "", NA_real_, as.numeric(plant_month))
	pdate <- ifelse(!is.na(pm_num) & s4pp$s4q13b != "", paste0(s4pp$s4q13b, "-", formatC(pm_num, width = 2, flag = "0")), NA_character_)

	vt <- rep(NA_character_, nrow(s4pp))
	vt[grepl("Traditional", s4pp$s4q11)] <- "traditional"
	vt[grepl("IMPROVED", s4pp$s4q11)] <- "improved"

	st <- tolower(gsub("^\\d+\\.\\s*", "", s4pp$s4q09))
	st[st == "too much rain"] <- "excess water"
	st[st == "too little rain"] <- "drought"
	st[st == "crop disease"] <- "disease"
	st[st == "depletion of soil"] <- "nutrient deficiency"
	st[st == "floods"] <- "flood"
	st[st == "insects"] <- "pests"
	st[st == "security problems"] <- "theft"
	st[grepl("shortage of seeds|bad seeds", st) | st == ""] <- "none"
	st[st == "other specify"] <- "other"

	d4pp <- data.frame(
		holder_id = s4pp$holder_id,
		hhid = s4pp$household_id,
		parcel_id = s4pp$parcel_id,
		field_id = s4pp$field_id,
		crop_id = s4pp$crop_id,
		ea_id = s4pp$ea_id,
		crop = carobiner::replace_values(gsub("^\\d+\\.\\s*", "", tolower(s4pp$s4q01b)), crop_from, crop_to, must_have = FALSE),
		intercropped = s4pp$s4q02 == "2. Mixed",
		variety_type = vt,
		stress = st,
		insecticide_used = ifelse(s4pp$s4q05 == "", NA, s4pp$s4q05 == "1. YES"),
		herbicide_used = ifelse(s4pp$s4q06 == "", NA, s4pp$s4q06 == "1. YES"),
		fungicide_used = ifelse(s4pp$s4q07 == "", NA, s4pp$s4q07 == "1. YES"),
		seed_kg = seed_kg,
		planting_date = pdate
	)

	# Crop-cut module (4m x 4m = 16 m2 quadrant -> * 625 for kg/ha)
	harv_day <- as.numeric(s9app$sccq02a)
	harv_month <- as.numeric(s9app$sccq02b)
	hdate <- ifelse(
		is.na(harv_month) | harv_month < 1 | harv_month > 12,
		"2019",
		ifelse(
			is.na(harv_day) | harv_day < 1 | harv_day > 31,
			paste0("2019-", formatC(harv_month, width = 2, flag = "0")),
			paste0("2019-", formatC(harv_month, width = 2, flag = "0"), "-", formatC(harv_day, width = 2, flag = "0"))
		)
	)
	hdate[hdate %in% c("2019-02-29", "2019-02-30", "2019-02-31")] <- "2019-02"

	d9app <- data.frame(
		holder_id = s9app$holder_id,
		hhid = s9app$household_id,
		ea_id = s9app$ea_id,
		parcel_id = s9app$parcel_id,
		field_id = s9app$field_id,
		crop_id = s9app$crop_id,
		crop = carobiner::replace_values(gsub("^\\d+\\.\\s*", "", tolower(s9app$s4q01b)), crop_from, crop_to, must_have = FALSE),
		harvest_date = hdate,
		yield = as.numeric(s9app$sccq03) * 625,
		yield_dry = as.numeric(s9app$sccq04) * 625,
		crop_cut = TRUE
	)
	d9app <- d9app[!is.na(d9app$yield), ]

	d <- merge(dcpp, geo, by = c("hhid", "ea_id"))
	d <- merge(d, d3pp, by = c("holder_id", "hhid", "ea_id"))
	d <- merge(d, d4pp, by = c("holder_id", "hhid", "ea_id", "parcel_id", "field_id"))
	d <- merge(d, d9app, by = c("holder_id", "hhid", "ea_id", "parcel_id", "field_id", "crop_id", "crop"), all.x = TRUE)

	d$seed_rate <- ifelse(!is.na(d$seed_kg) & !is.na(d$field_size) & d$field_size > 0, d$seed_kg / d$field_size, NA_real_)
	d$seed_kg <- NULL

	d$yield_moisture <- ifelse(!is.na(d$yield) & !is.na(d$yield_dry) & d$yield > 0 & d$yield_dry <= d$yield,
		100 * (1 - d$yield_dry / d$yield), NA_real_)
	d$ea_id <- d$holder_id <- d$parcel_id <- d$crop_id <- NULL

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "wheat", "barley", "teff", "sorghum", "millet", "oats", "rice", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("chickpea", "pea", "white lupin", "groundnut", "green bean", "faba bean", "lentil", "flax", "mung bean", "noug", "rapeseed", "kidney bean", "soybean", "sesame", "sunflower", "coffee", "cotton", "pulse", "oilseed", "fenugreek", "vetch", "grass pea")] <- "seed"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("beetroot", "carrot", "sweetpotato", "cassava", "taro", "root")] <- "roots"
	d$yield_part[d$crop %in% c("onion", "garlic", "shallot")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "kale", "lettuce", "spinach", "swiss chard", "khat", "vegetable", "pasture")] <- "leaves"
	d$yield_part[d$crop %in% c("apple", "avocado", "banana", "chili pepper", "bell pepper", "pineapple", "pumpkin", "tomato", "lemon", "mandarin", "mango", "orange", "papaya", "guava", "peach", "soursop", "white sapote", "erect prickly pear", "fruit")] <- "fruit"
	d$yield_part[d$crop %in% c("sugarcane", "enset")] <- "stems"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$trial_id <- as.character(seq_len(nrow(d)))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$country <- "Ethiopia"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

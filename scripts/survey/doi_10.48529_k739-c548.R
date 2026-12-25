# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
## slope_class (character): slope of the field as a class (flat, moderate slope, steep slope)
## NEW VALUES
## season: meher

carob_script <- function(path) {

"
Ethiopia: Socioeconomic Survey 2018-2019

The Ethiopia Socioeconomic Survey (ESS) is a collaborative project between the Central Statistics Agency of Ethiopia (CSA) and the World Bank Living Standards Measurement Study - Integrated Surveys on Agriculture (LSMS-ISA) team. ESS 2018/19 (wave 4) is a new panel that is representative for all regions. Farm households were visited after planting (September to December 2018) and after harvest (February to March 2019). Fields were measured with GPS, and for a sample of fields a 4 x 4 m crop cut was taken.
"

issues <- "
	Crop-cut weights of 0 kg (139 records) were set to NA, and also the 12 crop cuts of cereals, pulses and oilseeds with a yield above 10,000 kg/ha (e.g. 200 kg of teff on 16 m2). In 7 crop cuts the dry weight is larger than the fresh weight; they were kept.
	The farmer-reported harvest (s9q06, in kg, as estimated by the survey from local units) is divided by the GPS area of the field times the share of the field with the crop. Harvests that were 'cut but not yet piled' or 'piled, unshelled, not yet threshed' (2,118 records) are not used, because that weight is not the weight of grain. Yields of cereals, pulses and oilseeds above 10,000 kg/ha (80 records), yields of other crops above 100,000 kg/ha (20 records) and harvests of 0 kg or less (86 records) were set to NA.
	Values per hectare (farmer-reported yield, seed rate, fertilizer) are NA if the area with the crop is smaller than 0.005 ha (50 m2) (4,236 of 16,913 records); yields computed for such small areas are much too high (e.g. the median sorghum yield is 6,120 kg/ha for areas between 10 and 50 m2 and 1,240 kg/ha for all fields). Crop-cut yields do not depend on the field area and were kept.
	Fertilizer is reported for the field. N, P and S rates are for urea (46% N), DAP (18% N, 20.1% P) and NPS (19% N, 16.6% P, 7% S), and they are NA if 'other chemical fertilizer' was used (its composition is not known). Fertilizer amounts above 1,000 kg/ha (123 records) were set to NA.
	Negative seed amounts (11 records) and seed rates of cereals, pulses and oilseeds above 1,000 kg/ha (51 records) were set to NA. No seed rate is given for other crops, because it is not clear if the amount refers to seed, seedlings, cuttings or tubers.
	There are 25 records for a crop that is listed twice on the same field (with a different crop id); they were kept.
	Planting dates were reported in the Ethiopian calendar (month and year). They were changed to the Gregorian calendar with the month names used in the questionnaire (e.g. month 10 of 2010 is June 2018). The original script used the Ethiopian year (2010) as the Gregorian year. The dates of the crop cuts (Ethiopian day and month of 2011) were also changed to Gregorian dates; the original script used the Ethiopian month number as the Gregorian month. Planting dates in 2019 (after the interview; 89 records) were set to NA.
	Most coffee was 'picked'. This is taken to be cherries, with yield_part 'fruit'. It is 'seed' for shelled coffee, and NA if the condition is not known.
	Only the month in which the farmer-reported harvest ended is known. The harvest date is NA if that was April to August (17 records), because 2019 would be after the interview and 2018 is not plausible for most of these crops. One crop cut has a date before planting, and that harvest date was also set to NA.
	The coordinates are those of the household, which were displaced by the data providers to protect privacy.
"

notes <- "
	One record for each crop on each field (sect4_pp_w4.csv), joined with the field (sect3_pp_w4.csv) by holder, parcel and field, and with the crop cut (sect9a_pp_w4.csv) and the harvest (sect9_ph_w4.csv) by holder, parcel, field and crop.
	yield is the dry weight of the 4 x 4 m crop cut (kg x 625) where a crop cut was taken (crop_cut is TRUE), and else the farmer-reported yield. For crop-cut records, the farmer-reported yield is in yield_farmer The fresh weight of the crop cut is not included.
	field_size is the GPS (or rope and compass) area of the field times the share of the field with the crop.
	season_constraint is the cause of crop damage reported after harvest, or else the cause reported after planting.
	adm2 and adm3 are the zone and woreda names in the area conversion file (ET_local_area_unit_conversion.csv) for the region, zone and woreda codes.
	Not processed: farmer-reported field area in local units, amounts of pesticides, cost of seed and fertilizer, extension, fallow history, number of fruit trees, expected harvest and sales (reported after planting), share of crop damaged, harvest month, use and sale of the harvest (sect11_ph), labour (sect3 and sect10_ph), land tenure (sect2_pp), holder characteristics (sect1_pp), and the household, livestock and community modules.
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
		carob_completion = 40,
		carob_LLM = "Claude Opus 5.6",
		design = NA
	)

	hhgeo <- read.csv(ff[basename(ff) == "ETH_HouseholdGeovariables_Y4.csv"], colClasses = "character")
	s3pp <- read.csv(ff[basename(ff) == "sect3_pp_w4.csv"], colClasses = "character")
	s4pp <- read.csv(ff[basename(ff) == "sect4_pp_w4.csv"], colClasses = "character")
	s9app <- read.csv(ff[basename(ff) == "sect9a_pp_w4.csv"], colClasses = "character")
	s9ph <- read.csv(ff[basename(ff) == "sect9_ph_w4.csv"], colClasses = "character")
	admin <- read.csv(ff[basename(ff) == "ET_local_area_unit_conversion.csv"])

	geo <- data.frame(
		hhid = hhgeo$household_id,
		longitude = as.numeric(hhgeo$lon_mod),
		latitude = as.numeric(hhgeo$lat_mod)
	)

	admin <- unique(admin[, c("region", "zone", "woreda", "zonename", "woredaname")])
	names(admin)[4:5] <- c("adm2", "adm3")
	admin$adm2 <- tools::toTitleCase(tolower(admin$adm2))
	admin$adm2[admin$adm2 == "None"] <- NA
	admin$adm3 <- tools::toTitleCase(tolower(admin$adm3))

### fields
	famnt <- cbind(
		urea = as.numeric(s3pp$s3q21a),
		DAP = as.numeric(s3pp$s3q22a),
		NPS = as.numeric(s3pp$s3q23a),
		unknown = as.numeric(s3pp$s3q24a)
	)
	fused <- cbind(s3pp$s3q21, s3pp$s3q22, s3pp$s3q23, s3pp$s3q24) == "1. YES"
	# not used
	famnt[!fused] <- 0
	ftype <- rep("", nrow(s3pp))
	for (i in 1:4) {
		j <- which(fused[,i])
		ftype[j] <- paste(ftype[j], colnames(famnt)[i], sep=";")
	}
	ftype <- gsub("^;", "", ftype)
	ftype[ftype == ""] <- "none"
	ftype[s3pp$s3q21 == ""] <- NA

	omtype <- rep("", nrow(s3pp))
	omtype[s3pp$s3q25 == "1. YES"] <- "farmyard manure"
	i <- which(s3pp$s3q26 == "1. YES")
	omtype[i] <- paste(omtype[i], "compost", sep=";")
	i <- which(s3pp$s3q27 == "1. YES")
	omtype[i] <- paste(omtype[i], "unknown", sep=";")
	omtype <- gsub("^;", "", omtype)
	omtype[omtype == ""] <- "none"
	omtype[s3pp$s3q25 == ""] <- NA

	isource <- carobiner::replace_values(s3pp$s3q19,
		c("", "1. River", "3. Pond", "4. Harvested Water", "5. Under-ground water", "6. Dam"),
		c(NA, "river", "pond", "harvested rainwater", "groundwater", "dam"))
	ilift <- carobiner::replace_values(s3pp$s3q20,
		c("", "1. RIVER DIVERSION", "2. PRESSURE TREADLE PUMP", "3. MOTORIZED PUMP", "4. HAND PULL", "5. OTHER (SPECIFY)"),
		c(NA, "gravity", "treadle pump", "motorized pump", "manual", NA))
	slope <- carobiner::replace_values(s3pp$s3q12,
		c("", "1. Flat", "2. Sloppy - Moderate", "3. Sloppy - Steep"),
		c(NA, "flat", "moderate slope", "steep slope"))

	field_ha <- as.numeric(s3pp$s3q08) / 10000
	field_ha[which(field_ha <= 0)] <- NA

	d3pp <- data.frame(
		holder_id = s3pp$holder_id,
		parcel_id = s3pp$parcel_id,
		field = s3pp$field_id,
		region = as.integer(gsub("\\..*", "", s3pp$saq01)),
		zone = as.integer(s3pp$saq02),
		woreda = as.integer(s3pp$saq03),
		field_ha = field_ha,
		slope_class = slope,
		irrigated = ifelse(s3pp$s3q17 == "", NA, s3pp$s3q17 == "1. YES"),
		irrigation_source = isource,
		irrigation_lifting = ilift,
		fertilizer_used = ifelse(s3pp$s3q21 == "", NA, rowSums(fused) > 0),
		fertilizer_type = ftype,
		fert_kg = rowSums(famnt),
		N_kg = famnt[,1] * 0.46 + famnt[,2] * 0.18 + famnt[,3] * 0.19,
		P_kg = famnt[,2] * 0.201 + famnt[,3] * 0.166,
		S_kg = famnt[,3] * 0.07,
		OM_used = ifelse(s3pp$s3q25 == "", NA, omtype != "none"),
		OM_type = omtype
	)
	# composition of the other fertilizer is not known
	i <- which(fused[,4])
	d3pp$N_kg[i] <- d3pp$P_kg[i] <- d3pp$S_kg[i] <- NA
	i <- which(s3pp$s3q21 == "")
	d3pp$fert_kg[i] <- d3pp$N_kg[i] <- d3pp$P_kg[i] <- d3pp$S_kg[i] <- NA

	d3pp <- merge(d3pp, admin, by=c("region", "zone", "woreda"), all.x=TRUE)
	adm1_names <- c("Tigray", "Afar", "Amhara", "Oromia", "Somali", "Benshangul-Gumaz", "Southern Nations, Nationalities and Peoples", NA, NA, NA, NA, "Gambela Peoples", "Harari People", "Addis Abeba", "Dire Dawa")
	d3pp$adm1 <- adm1_names[d3pp$region]
	d3pp$region <- d3pp$zone <- d3pp$woreda <- NULL

### crops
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

	crop_name <- function(x) {
		carobiner::replace_values(gsub("^\\d+\\.\\s*", "", tolower(x)), crop_from, crop_to, must_have = FALSE)
	}

	seed_kg <- as.numeric(s4pp$s4q11a)
	seed_kg[which(seed_kg < 0)] <- NA
	# tree crops: number of seedlings
	seed_kg[s4pp$s4q15 == "1. YES"] <- NA

	# Ethiopian months, with the names used in the questionnaire. 1 is September, 13 is Pagume (early September)
	pm <- as.integer(gsub("\\..*", "", s4pp$s4q13a))
	py <- as.integer(s4pp$s4q13b)
	# Ethiopian year to Gregorian year
	gy <- py + ifelse(pm < 5, 7, 8)
	gm <- c(9:12, 1:9)[pm]
	pdate <- paste0(gy, "-", formatC(gm, width = 2, flag = "0"))
	pdate[is.na(pm) | is.na(py)] <- NA
	# after the interview (September to December 2018)
	pdate[which(gy == 2019)] <- NA

	vt <- rep(NA, nrow(s4pp))
	vt[grepl("Traditional", s4pp$s4q11)] <- "local"
	vt[grepl("IMPROVED", s4pp$s4q11)] <- "improved"

	constraint <- function(x) {
		x <- tolower(gsub("^\\d+\\.\\s*", "", x))
		carobiner::replace_values(x,
			c("", "too much rain", "too little rain", "insects", "crop disease", "weeds", "hail", "frost", "floods", "wild animals", "locust", "birds", "shortage of seeds", "depletion of soil", "depletion of soil fertility", "security problems", "bad seeds", "spoiled seeds", "other specify", "other (specify)"),
			c(NA, "excess water", "drought", "pests", "disease", "weeds", "hail", "frost", "flood", "wild animals", "locust", "birds", "other", "nutrient deficiency", "nutrient deficiency", "other", "other", "other", "other", "other"), must_have = FALSE)
	}
	stress_pp <- constraint(s4pp$s4q09)
	stress_pp[s4pp$s4q08 == "2. NO"] <- "none"

	d <- data.frame(
		holder_id = s4pp$holder_id,
		hhid = s4pp$household_id,
		parcel_id = s4pp$parcel_id,
		field = s4pp$field_id,
		crop_id = s4pp$crop_id,
		crop = crop_name(s4pp$s4q01b),
		crop_fraction = ifelse(s4pp$s4q02 == "1. Pure Stand", 1, as.numeric(s4pp$s4q03) / 100),
		mixed = s4pp$s4q02 == "2. Mixed",
		variety_type = vt,
		stress_pp = stress_pp,
		insecticide_used = ifelse(s4pp$s4q05 == "", NA, s4pp$s4q05 == "1. YES"),
		herbicide_used = ifelse(s4pp$s4q06 == "", NA, s4pp$s4q06 == "1. YES"),
		fungicide_used = ifelse(s4pp$s4q07 == "", NA, s4pp$s4q07 == "1. YES"),
		planting_method = carobiner::replace_values(s4pp$s4q14, c("", "1. BROADCAST PLANTING", "2. RAW PLANTING"), c(NA, "broadcasting", "line sowing")),
		seed_kg = seed_kg,
		planting_date = pdate
	)
	# no prevention measures
	i <- which(s4pp$s4q04 == "2. NO")
	d$insecticide_used[i] <- d$herbicide_used[i] <- d$fungicide_used[i] <- FALSE

### crop cuts (4 x 4 m)
	# Ethiopian day and month of 2011. 1 Meskerem 2011 is 11 September 2018
	cday <- as.numeric(s9app$sccq02a)
	cmonth <- as.numeric(s9app$sccq02b)
	cdate <- as.Date("2018-09-11") + (cmonth - 1) * 30 + (cday - 1)
	cdate[which(cmonth < 1 | cmonth > 13 | cday < 1 | cday > 30)] <- NA
	dcut <- data.frame(
		holder_id = s9app$holder_id,
		parcel_id = s9app$parcel_id,
		field = s9app$field_id,
		crop_id = s9app$crop_id,
		cut_date = as.character(cdate),
		cut_fresh = as.numeric(s9app$sccq03) * 625,
		cut_dry = as.numeric(s9app$sccq04) * 625
	)
	dcut <- dcut[which(dcut$cut_dry > 0), ]

### harvest
	stress_ph <- constraint(s9ph$s9q14)
	stress_ph[s9ph$s9q13 == "2. NO"] <- "none"
	hm <- as.integer(gsub("\\..*", "", s9ph$s9q08b))
	# April to August are after the interview (January to March 2019)
	hm[hm %in% 8:12] <- NA
	hyear <- ifelse(hm %in% 5:7, 2019, 2018)
	hdate <- paste0(hyear, "-", formatC(c(9:12, 1:9)[hm], width = 2, flag = "0"))
	hdate[is.na(hm)] <- NA
	dph <- data.frame(
		holder_id = s9ph$holder_id,
		parcel_id = s9ph$parcel_id,
		field = s9ph$field_id,
		crop_id = s9ph$crop_id,
		harv_kg = as.numeric(s9ph$s9q06),
		state = s9ph$s9q07,
		ph_date = hdate,
		stress_ph = stress_ph
	)

	d <- merge(d, d3pp, by = c("holder_id", "parcel_id", "field"), all.x = TRUE)
	d <- merge(d, dcut, by = c("holder_id", "parcel_id", "field", "crop_id"), all.x = TRUE)
	d <- merge(d, dph, by = c("holder_id", "parcel_id", "field", "crop_id"), all.x = TRUE)
	d <- merge(d, geo, by = "hhid", all.x = TRUE)

	# other crops on the field
	fk <- paste(d$holder_id, d$parcel_id, d$field)
	crops <- tapply(d$crop, fk, function(x) x)
	d$intercrops <- "none"
	for (i in which(d$mixed & fk %in% fk[duplicated(fk)])) {
		oth <- unique(crops[[fk[i]]])
		oth <- oth[oth != d$crop[i]]
		if (length(oth) > 0) d$intercrops[i] <- paste(sort(oth), collapse = ";")
	}

	# number of the holder in the household, parcel, field
	d$field_id <- paste(substring(d$holder_id, nchar(d$holder_id) - 1), d$parcel_id, d$field, sep = "-")
	d$field_size <- d$field_ha * d$crop_fraction
	d$field_size[which(d$field_size == 0)] <- NA
	# no values per ha for very small areas
	area <- d$field_size
	area[which(area < 0.005)] <- NA
	field_ha <- d$field_ha
	field_ha[is.na(area)] <- NA

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "wheat", "barley", "teff", "sorghum", "millet", "oats", "rice", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("chickpea", "pea", "white lupin", "groundnut", "green bean", "faba bean", "lentil", "flax", "mung bean", "noug", "rapeseed", "kidney bean", "soybean", "sesame", "sunflower", "cotton", "pulse", "oilseed", "fenugreek", "vetch", "grass pea")] <- "seed"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("beetroot", "carrot", "sweetpotato", "cassava", "taro", "root")] <- "roots"
	d$yield_part[d$crop %in% c("onion", "garlic", "shallot")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "kale", "lettuce", "spinach", "swiss chard", "khat", "vegetable", "pasture")] <- "leaves"
	d$yield_part[d$crop %in% c("apple", "avocado", "banana", "chili pepper", "bell pepper", "pineapple", "pumpkin", "tomato", "lemon", "mandarin", "mango", "orange", "papaya", "guava", "peach", "soursop", "white sapote", "erect prickly pear", "fruit")] <- "fruit"
	d$yield_part[d$crop %in% c("sugarcane", "enset")] <- "stems"
	# coffee can be picked (cherries) or shelled (beans)
	i <- which(d$crop == "coffee")
	d$yield_part[i] <- c("fruit", "seed")[match(d$state[i], c("1. PICKED (eg. COFFEE)", "4. SHELLED/THRESHED"))]
	annual <- d$yield_part %in% c("grain", "seed") & d$crop != "coffee"

	# farmer-reported yield
	d$harv_kg[which(d$harv_kg <= 0)] <- NA
	d$harv_kg[d$state %in% c("2. CUT (BUT NOT YET PILED)", "3. PILED/UNSHELLED/NOT YET THRESHED")] <- NA
	yfarmer <- d$harv_kg / area
	yfarmer[which(yfarmer > 10000 & annual)] <- NA
	yfarmer[which(yfarmer > 100000)] <- NA
	# crop cuts of 16 kg or more of grain or seed on 16 m2
	d$cut_dry[which(d$cut_dry > 10000 & annual)] <- NA

	d$crop_cut <- !is.na(d$cut_dry)
	d$yield <- ifelse(d$crop_cut, d$cut_dry, yfarmer)
	d$yield_farmer <- ifelse(d$crop_cut, yfarmer, NA)
	d$harvest_date <- ifelse(d$crop_cut, d$cut_date, d$ph_date)
	# before planting
	d$harvest_date[which(substr(d$harvest_date, 1, 7) < d$planting_date)] <- NA
	d$yield_isfresh <- TRUE

	# other crops: seedlings, cuttings or tubers, the unit is not clear
	d$seed_rate <- ifelse(annual, d$seed_kg / area, NA)
	d$seed_rate[which(d$seed_rate > 1000)] <- NA

	d$fertilizer_amount <- d$fert_kg / field_ha
	d$N_fertilizer <- d$N_kg / field_ha
	d$P_fertilizer <- d$P_kg / field_ha
	d$S_fertilizer <- d$S_kg / field_ha
	d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- d$S_fertilizer[i] <- NA

	d$season_constraint <- ifelse(is.na(d$stress_ph), d$stress_pp, d$stress_ph)

	d$holder_id <- d$parcel_id <- d$field <- d$crop_id <- d$crop_fraction <- d$mixed <- d$stress_pp <- d$stress_ph <- NULL
	d$seed_kg <- d$field_ha <- d$fert_kg <- d$N_kg <- d$P_kg <- d$S_kg <- d$cut_date <- d$cut_fresh <- d$cut_dry <- NULL
	d$harv_kg <- d$state <- d$ph_date <- NULL

	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$country <- "Ethiopia"
	d$currency <- "ETB"
	d$survey_year <- 2018L
	d$season <- "meher"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

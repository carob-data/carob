# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
## slope_class (character): slope of the field as a class (flat, moderate slope, steep slope)
## NEW VALUES
## season: meher

carob_script <- function(path) {

"
Ethiopia: Socioeconomic Survey 2013-2014

The Ethiopia Socioeconomic Survey (ESS) is a collaborative project between the Central Statistics Agency of Ethiopia (CSA) and the World Bank Living Standards Measurement Study - Integrated Surveys on Agriculture (LSMS-ISA) team. ESS 2013/14 is the second wave of the panel that started in 2011/12. Farm households were visited after planting (September and October 2013) and after harvest (February to April 2014). Fields were measured with GPS or rope and compass, and for a sample of fields a 4 x 4 m crop cut was taken.
"

issues <- "
	The survey description says that crop cuts were 2 x 2 m, but Desiere and Jolliffe (2018, Journal of Development Economics 130:84-98) state that they were 4 x 4 m in this survey. The weights agree with 4 x 4 m: median crop-cut yields of maize, wheat and teff are then close to the farmer-reported yields, and about four times higher for 2 x 2 m.
	Crop cuts of cereals, pulses and oilseeds with a yield above 10,000 kg/ha (2 records) were set to NA. The dry weight is larger than the fresh weight in 35 crop cuts; they were kept.
	The farmer-reported harvest is the estimate in kg given in the survey (ph_s9q05) for amounts in local units. It is NA if it differs more than two times from an amount in kg or quintal (545 records). Harvests that were cut but not yet piled, or piled, unshelled and not yet threshed (1,688 records), were not used, because that weight is not the weight of grain.
	605 harvest records were listed twice; one was kept.
	Most coffee was 'picked'. This is taken to be cherries, with yield_part 'fruit'. It is 'seed' for shelled coffee, and NA if the condition is not known.
	Farmer-reported yields of cereals, pulses and oilseeds above 10,000 kg/ha (146 records) and of other crops above 100,000 kg/ha (11) were set to NA, and so were farmer-reported yields (27 records) and crop cuts (2) below 10 kg/ha.
	Values per hectare (farmer-reported yield, seed rate, fertilizer) are NA if the area with the crop is smaller than 0.005 ha (50 m2) (6,400 records). Crop-cut yields do not depend on the field area and were kept.
	The GPS area of 5 fields was set to NA because it is above 10 ha while the farmer reported a much smaller field.
	Fertilizer is reported for the field. N and P rates are for urea (46% N) and DAP (18% N, 20.1% P), and they are NA if another inorganic fertilizer was used (its type and amount were not asked). Fertilizer amounts above 1,000 kg/ha (86 records) were set to NA.
	Seed rates of cereals, pulses and oilseeds above 1,000 kg/ha (70 records) were set to NA. No seed rate is given for other crops, because it is not clear if the amount refers to seed, seedlings, cuttings or tubers.
	The dictionary has yes and no for the sowing technique; 1 is broadcasting and 2 is sowing in rows, as in the 2015-16 survey.
	Planting and crop-cut dates are in the Ethiopian calendar and were changed to Gregorian dates. Planting dates after the interview (195 records), before the year 1940 of the Ethiopian calendar (1), or of annual crops more than one year before the survey (34), and crop-cut months outside the harvest season (15), were set to NA.
	The codes 7 and 8 for the cause of crop damage are frost and floods in the post-planting questionnaire, but floods and frost in the post-harvest questionnaire.
	The coordinates are those of the enumeration area, displaced by the data providers to protect privacy. A few points near the border are in Sudan or South Sudan because of that; they were kept.
	This is a panel survey: most households are also in the 2011-12 (doi:10.48529/xr4w-cw07) and 2015-16 (doi:10.48529/ampf-7988) surveys. hhid is the household id of the 2011-12 survey, or household_id2 for the 84 farm households that were new in 2013-14, so that it links the three surveys. The households in the 2018-19 survey (doi:10.48529/k739-c548) are a new sample.
"

notes <- "
	One record for each crop on each field (sect4_pp), joined with the field (sect3_pp) by holder, parcel and field, and with the crop cut (sect9a_ph) and harvest (sect9_ph) by holder, parcel, field and crop.
	yield is the dry weight of the 4 x 4 m crop cut (kg x 625) where a crop cut was taken (crop_cut is TRUE), and else the farmer-reported yield. For crop-cut records, the farmer-reported yield is in yield_farmer. The fresh weight of the crop cut is not included.
	field_size is the area of the field times the share of the field with the crop. The area is from GPS, or from rope and compass if there is no GPS area or if the GPS area is smaller than 500 m2 (8,832 fields), because GPS is not precise for small fields. 1,941 fields were not measured; the farmer-reported area was not used.
	season_constraint is the cause of crop damage reported after harvest, or else the cause reported after planting.
	soil_type and soil_quality are as reported by the farmer for the parcel.
	adm2 and adm3 are the zone and woreda names in the area conversion file for the region, zone and woreda codes; that file does not have all woredas.
	4 records without a known crop (comtatie, other cash crops) were removed.
	sect12_ph has the harvest of trees and root crops by holder. These harvests are also in sect9_ph by field, and that was used.
	Not processed: farmer-reported field area in local units, amounts of pesticides, cost of seed and fertilizer, extension, fallow history, number of fruit trees, share of crop damaged, start of the harvest, use and sale of the harvest (sect11_ph, sect12_ph), labour, land tenure, land preparation, holder characteristics, and the household, livestock and community modules.
"

	uri <- "doi:10.48529/td1q-et67"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		publication = NA,
		carob_contributor = NA,
		data_organization = "ESS;WB",
		data_citation = "Central Statistical Agency; Living Standards Measurement Study Team. Ethiopia - Socioeconomic Survey 2013-2014. World Bank. https://doi.org/10.48529/td1q-et67",
		project = "LSMS-ISA",
		carob_date = "202?-??-??",
		carob_effort = 0,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 50,
		carob_LLM = "GPT-6 Luna;Claude Opus 5.6",
		design = NA
	)

	ids <- c(holder_id = "character", household_id = "character", household_id2 = "character")
	hhgeo <- read.csv(ff[basename(ff) == "Pub_ETH_HouseholdGeovars_Y2.csv"], colClasses = ids[2:3])
	s2pp <- read.csv(ff[basename(ff) == "sect2_pp_w2.csv"], colClasses = ids)
	s3pp <- read.csv(ff[basename(ff) == "sect3_pp_w2.csv"], colClasses = ids)
	s4pp <- read.csv(ff[basename(ff) == "sect4_pp_w2.csv"], colClasses = ids)
	s9cut <- read.csv(ff[basename(ff) == "sect9a_ph_w2.csv"], colClasses = ids)
	s9ph <- read.csv(ff[basename(ff) == "sect9_ph_w2.csv"], colClasses = ids)
	admin <- read.csv(ff[basename(ff) == "ET_local_area_unit_conversion.csv"])
	# some harvest records are listed twice
	s9ph <- unique(s9ph)

	geo <- data.frame(
		household_id2 = hhgeo$household_id2,
		longitude = as.numeric(hhgeo$lon_dd_mod),
		latitude = as.numeric(hhgeo$lat_dd_mod)
	)

	admin <- unique(admin[, c("region", "zone", "woreda", "zonename", "woredaname")])
	names(admin)[4:5] <- c("adm2", "adm3")
	admin$adm2 <- tools::toTitleCase(tolower(admin$adm2))
	admin$adm2[admin$adm2 %in% c("", "None")] <- NA
	admin$adm3 <- tools::toTitleCase(tolower(admin$adm3))

### fields
	# fertilizer and organic matter (1 is yes, 2 is no)
	famnt <- cbind(
		urea = as.numeric(s3pp$pp_s3q16_a),
		DAP = as.numeric(s3pp$pp_s3q19_a),
		# amount not reported
		unknown = NA
	)
	fused <- cbind(s3pp$pp_s3q15, s3pp$pp_s3q18, s3pp$pp_s3q20a) %in% "1"
	fused <- matrix(fused, ncol = ncol(famnt))
	# not used
	famnt[!fused] <- 0
	ftype <- rep("", nrow(s3pp))
	for (i in 1:ncol(famnt)) {
		j <- which(fused[,i])
		ftype[j] <- paste(ftype[j], colnames(famnt)[i], sep=";")
	}
	ftype <- gsub("^;", "", ftype)
	ftype[ftype == ""] <- "none"

	omtype <- rep("", nrow(s3pp))
	omtype[which(s3pp$pp_s3q21 == "1")] <- "farmyard manure"
	i <- which(s3pp$pp_s3q23 == "1")
	omtype[i] <- paste(omtype[i], "compost", sep=";")
	i <- which(s3pp$pp_s3q25 == "1")
	omtype[i] <- paste(omtype[i], "unknown", sep=";")
	omtype <- gsub("^;", "", omtype)
	omtype[omtype == ""] <- "none"

	# question not answered, or fertilizer was used but the type was not reported
	nofert <- which(!(s3pp$pp_s3q14 %in% c("1", "2")) | (s3pp$pp_s3q14 == "1" & ftype == "none" & omtype == "none"))
	ftype[nofert] <- NA
	omtype[nofert] <- NA

	isource <- c("river", "lake", "pond", "harvested rainwater")[match(s3pp$pp_s3q13, 1:4)]
	other <- tolower(s3pp$pp_s3q13_other)
	isource[grepl("borehole", other)] <- "groundwater"
	isource[grepl("piped", other)] <- "piped supply"
	isource[other == "spring"] <- "spring"
	isource[other == "water harvested"] <- "harvested rainwater"
	slope <- c("flat", "moderate slope", "steep slope")[match(s3pp$pp_s3q09, 1:3)]

	# m2, with GPS, and with rope and compass
	gps <- as.numeric(s3pp$pp_s3q05_a)
	gps[which(gps <= 0)] <- NA
	rope <- as.numeric(s3pp$pp_s3q08_b)
	rope[which(rope <= 0)] <- NA
	# GPS is not precise for small fields
	i <- which(is.na(gps) | (gps < 500 & !is.na(rope)))
	field_m2 <- gps
	field_m2[i] <- rope[i]
	# fields above 10 ha where the farmer reported fewer than 5 ha, timad or boy (or m2)
	i <- which(field_m2 > 100000 & (as.numeric(s3pp$pp_s3q02_a) < 5 | s3pp$pp_s3q02_c == "2"))
	field_m2[i] <- NA

	d3pp <- data.frame(
		holder_id = s3pp$holder_id,
		parcel_id = as.integer(s3pp$parcel_id),
		field = as.integer(s3pp$field_id),
		field_ha = field_m2 / 10000,
		slope_class = slope,
		irrigated = c(TRUE, FALSE)[match(s3pp$pp_s3q12, 1:2)],
		irrigation_source = isource,
		fertilizer_used = ftype != "none",
		fertilizer_type = ftype,
		fert_kg = rowSums(famnt),
		N_kg = famnt[,1] * 0.46 + famnt[,2] * 0.18,
		P_kg = famnt[,2] * 0.201,
		S_kg = 0,
		OM_used = omtype != "none",
		OM_type = omtype
	)
	# composition of the other fertilizer is not known
	i <- which(fused[,3])
	d3pp$N_kg[i] <- d3pp$P_kg[i] <- d3pp$S_kg[i] <- NA
	d3pp$fert_kg[nofert] <- d3pp$N_kg[nofert] <- d3pp$P_kg[nofert] <- d3pp$S_kg[nofert] <- NA

	soil <- unique(data.frame(
		holder_id = s2pp$holder_id,
		parcel_id = as.integer(s2pp$parcel_id),
		soil_type = c("Leptosol", "Cambisol", "Vertisol", "Luvisol", "mixed")[match(s2pp$pp_s2q14, 1:5)],
		soil_quality = c("good", "fair", "poor")[match(s2pp$pp_s2q15, 1:3)]
	))
	d3pp <- merge(d3pp, soil, by=c("holder_id", "parcel_id"), all.x=TRUE)

### crops
	# crop codes (sect4_pp_w2_dictionary.csv)
	crop_codes <- c(
		"barley" = 1, "maize" = 2, "millet" = 3, "oats" = 4, "rice" = 5, "sorghum" = 6, "teff" = 7, "wheat" = 8, "roman" = 9, "cassava" = 10,
		"chick peas" = 11, "haricot beans" = 12, "horse beans" = 13, "lentils" = 14, "field peas" = 15, "vetch" = 16, "gibto" = 17, "soya beans" = 18, "cactus" = 19, "fennel" = 20,
		"lineseed" = 23, "ground nuts" = 24, "nueg" = 25, "rape seed" = 26, "sesame" = 27, "sunflower" = 28, "black cumin" = 31, "black pepper" = 32, "cardamon" = 33, "fenugreek" = 36,
		"ginger" = 37, "red pepper" = 38, "tumeric" = 39, "white lumin" = 40, "apples" = 41, "bananas" = 42, "lemons" = 44, "mandarins" = 45, "mangos" = 46, "oranges" = 47,
		"papaya" = 48, "pinapples" = 49, "citron" = 50, "beer root" = 51, "cabbage" = 52, "carrot" = 53, "cauliflower" = 54, "garlic" = 55, "kale" = 56, "lettuce" = 57,
		"onion" = 58, "green pepper" = 59, "potatoes" = 60, "pumpkins" = 61, "sweet potato" = 62, "tomatoes" = 63, "godere" = 64, "guava" = 65, "peach" = 66, "spinach" = 69,
		"green beans" = 70, "chat" = 71, "coffee" = 72, "cotton" = 73, "enset" = 74, "gesho" = 75, "sugar cane" = 76, "tobacco" = 78, "coriander" = 79, "rue" = 81,
		"gishita" = 82, "avocados" = 84, "boye/yam" = 95, "other root c" = 98, "amboshika" = 108, "comtatie" = 111, "kazmir" = 112, "other fruits" = 115, "timiz kimem" = 116, "other spices" = 117,
		"other pulses" = 118, "other oil seed" = 119, "other cereal" = 120, "other case crops" = 121, "other vegetable" = 123
	)
	crop_from <- c(
		"amboshika", "cactus", "apples", "avocados", "bananas", "beer root", "black pepper", "boye/yam", "cardamon", "castor beans", "chat", "chick peas",
		"chilies", "cotton seed", "dates", "feto", "field peas", "gibto", "grapes", "green beans", "ground nuts", "haricot beans", "horse beans", "lentils",
		"lineseed", "mung bean/ masho", "mengibin/ masho", "nueg", "pinapples", "potatoes", "pumpkins", "green pepper",
		"red pepper", "rape seed", "red kideny beans", "roman", "soya beans", "sugar cane", "sweet potato", "timiz kimem",
		"tomatoes", "tumeric", "lemons", "mandarins", "mangos", "oranges", "other cereal", "other fruits",
		"other pulses", "other root c", "other vegetable", "other oil seed", "gishita", "godere",
		"kazmir", "shiferaw", "white lumin", "sacred basil", "grazing land", "temporary gr",
		"other spices", "other land", "other case crops", "others", "comtatie"
	)
	crop_to <- c(
		"erect prickly pear", "erect prickly pear", "apple", "avocado", "banana", "beetroot", "pepper", "yam", "cardamom", "castor bean", "khat", "chickpea",
		"chili pepper", "cotton", "date", "garden cress", "pea", "white lupin", "grape", "green bean", "groundnut", "green bean", "faba bean", "lentil",
		"flax", "mung bean", "mung bean", "noug", "pineapple", "potato", "pumpkin", "bell pepper",
		"chili pepper", "rapeseed", "kidney bean", "pomegranate", "soybean", "sugarcane", "sweetpotato", "spices",
		"tomato", "turmeric", "lemon", "mandarin", "mango", "orange", "cereal", "fruit",
		"pulse", "root", "vegetable", "oilseed", "soursop", "taro",
		"white sapote", "moringa", "zira", "ethiopian basil", "pasture", "pasture",
		"spices", NA, NA, NA, NA
	)
	crop <- carobiner::replace_values(tolower(names(crop_codes))[match(s4pp$crop_code, crop_codes)], crop_from, crop_to, must_have = FALSE)
	# household_id is the id in the 2011-12 survey; new households do not have one
	i <- which(is.na(s4pp$household_id) | s4pp$household_id == "")
	s4pp$household_id[i] <- s4pp$household_id2[i]


	seed_kg <- as.numeric(s4pp$pp_s4q11b)
	seed_kg[which(seed_kg <= 0)] <- NA
	# tree crops: number of seedlings
	seed_kg[which(s4pp$pp_s4q13 == "1")] <- NA

	# Ethiopian months. 1 is September, 13 is Pagume (early September)
	pm <- as.integer(s4pp$pp_s4q12_a)
	py <- as.integer(s4pp$pp_s4q12_b)
	# impossible years
	py[which(py < 1940 | py > 2006)] <- NA
	pm[which(!(pm %in% 1:13))] <- NA
	# Ethiopian year to Gregorian year
	gy <- py + ifelse(pm < 5, 7, 8)
	gm <- c(9:12, 1:9)[pm]
	pdate <- paste0(gy, "-", formatC(gm, width = 2, flag = "0"))
	pdate[is.na(pm) | is.na(py)] <- NA
	# after the interview (September and October 2013)
	pdate[which(pdate > "2013-10")] <- NA

	# codes 7 and 8 are frost and floods after planting, and floods and frost after harvest
	stress_codes <- c("excess water", "drought", "pests", "disease", "weeds", "hail", "frost", "flood", "wild animals", "locust", "birds", "other", "nutrient deficiency", "other", "other", "other")
	stress_pp <- stress_codes[match(s4pp$pp_s4q09, 1:16)]
	stress_pp[which(s4pp$pp_s4q08 == "2")] <- "none"

	yesno <- c(TRUE, FALSE)
	d <- data.frame(
		holder_id = s4pp$holder_id,
		hhid = s4pp$household_id,
		household_id2 = s4pp$household_id2,
		parcel_id = as.integer(s4pp$parcel_id),
		field = as.integer(s4pp$field_id),
		region = as.integer(s4pp$saq01),
		zone = as.integer(s4pp$saq02),
		woreda = as.integer(s4pp$saq03),
		crop_code = as.integer(s4pp$crop_code),
		crop = crop,
		crop_fraction = ifelse(s4pp$pp_s4q02 == "1", 1, as.numeric(s4pp$pp_s4q03) / 100),
		mixed = s4pp$pp_s4q02 == "2",
		variety_type = c("local", "improved")[match(s4pp$pp_s4q11, 1:2)],
		stress_pp = stress_pp,
		insecticide_used = yesno[match(s4pp$pp_s4q05, 1:2)],
		herbicide_used = yesno[match(s4pp$pp_s4q06, 1:2)],
		fungicide_used = yesno[match(s4pp$pp_s4q07, 1:2)],
		planting_method = c("broadcasting", "line sowing")[match(s4pp$pp_s4q12b, 1:2)],
		seed_kg = seed_kg,
		planting_date = pdate
	)
	# no prevention measures
	i <- which(s4pp$pp_s4q04 == "2")
	d$insecticide_used[i] <- d$herbicide_used[i] <- d$fungicide_used[i] <- FALSE

### crop cuts (4 x 4 m)
	# Ethiopian day and month of 2006. 1 Meskerem 2006 is 11 September 2013
	cday <- as.numeric(s9cut$ph_s9q02_a)
	cmonth <- as.numeric(s9cut$ph_s9q02_b)
	cdate <- as.Date("2013-09-11") + (cmonth - 1) * 30 + (cday - 1)
	# outside the harvest season
	cdate[which(!(cmonth %in% 1:6 & cday %in% 1:30))] <- NA
	# kg and gram
	fresh <- rowSums(cbind(as.numeric(s9cut$ph_s9q03_a), as.numeric(s9cut$ph_s9q03_b) / 1000), na.rm = TRUE)
	dry <- rowSums(cbind(as.numeric(s9cut$ph_s9q05_a), as.numeric(s9cut$ph_s9q05_b) / 1000), na.rm = TRUE)
	dcut <- data.frame(
		holder_id = s9cut$holder_id,
		parcel_id = as.integer(s9cut$parcel_id),
		field = as.integer(s9cut$field_id),
		crop_code = as.integer(s9cut$crop_code),
		cut_date = as.character(cdate),
		cut_dry = dry * 625
	)
	dcut <- dcut[which(dcut$cut_dry > 0), ]

### harvest
	stress_codes[7:8] <- c("flood", "frost")
	stress_ph <- stress_codes[match(s9ph$ph_s9q12, 1:16)]
	stress_ph[which(s9ph$ph_s9q11 == "2")] <- "none"
	# last month of harvest, up to the interview (February to April 2014)
	hm <- as.integer(s9ph$ph_s9q07_b)
	hm[!(hm %in% 1:13)] <- NA
	hyear <- ifelse(hm %in% 5:8, 2014, 2013)
	hdate <- paste0(hyear, "-", formatC(c(9:12, 1:9)[hm], width = 2, flag = "0"))
	hdate[is.na(hm)] <- NA
	# estimate of the harvest in kg, for each unit
	harv_kg <- as.numeric(s9ph$ph_s9q05)
	qty <- as.numeric(s9ph$ph_s9q04_a)
	unit <- as.integer(s9ph$ph_s9q04_b)
	# estimate does not agree with the amount in kg or quintal (100 kg)
	ratio <- harv_kg / (qty * c(1, 100)[match(unit, c(1, 2))])
	i <- which(ratio > 2 | ratio < 0.5)
	harv_kg[i] <- NA
	# cut but not yet piled, or piled, unshelled, not yet threshed
	i <- which(s9ph$ph_s9q06 %in% c("2", "3"))
	harv_kg[i] <- NA
	dph <- data.frame(
		holder_id = s9ph$holder_id,
		parcel_id = as.integer(s9ph$parcel_id),
		field = as.integer(s9ph$field_id),
		crop_code = as.integer(s9ph$crop_code),
		harv_kg = harv_kg,
		condition = s9ph$ph_s9q06,
		ph_date = hdate,
		stress_ph = stress_ph
	)

	d <- merge(d, admin, by=c("region", "zone", "woreda"), all.x=TRUE)
	adm1_names <- c("Tigray", "Afar", "Amhara", "Oromia", "Somali", "Benshangul-Gumaz", "Southern Nations, Nationalities and Peoples", NA, NA, NA, NA, "Gambela Peoples", "Harari People", "Addis Abeba", "Dire Dawa")
	d$adm1 <- adm1_names[d$region]
	d$region <- d$zone <- d$woreda <- NULL

	d <- merge(d, d3pp, by = c("holder_id", "parcel_id", "field"), all.x = TRUE)
	d <- merge(d, dcut, by = c("holder_id", "parcel_id", "field", "crop_code"), all.x = TRUE)
	d <- merge(d, dph, by = c("holder_id", "parcel_id", "field", "crop_code"), all.x = TRUE)
	d <- merge(d, geo, by = "household_id2", all.x = TRUE)

	# other crops on the field
	fk <- paste(d$holder_id, d$parcel_id, d$field)
	crops <- tapply(d$crop, fk, function(x) x)
	d$intercrops <- "none"
	for (i in which(d$mixed & fk %in% fk[duplicated(fk)])) {
		oth <- unique(crops[[fk[i]]])
		oth <- oth[!(oth %in% c(d$crop[i], NA))]
		if (length(oth) > 0) d$intercrops[i] <- paste(sort(oth), collapse = ";")
	}
	d$intercrops[is.na(d$mixed)] <- NA
	# not a crop, or the crop is not known
	d <- d[!is.na(d$crop), ]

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
	d$yield_part[d$crop %in% c("chickpea", "pea", "white lupin", "groundnut", "green bean", "faba bean", "lentil", "flax", "mung bean", "noug", "rapeseed", "kidney bean", "soybean", "sesame", "sunflower", "cotton", "pulse", "oilseed", "fenugreek", "vetch", "black cumin", "coriander", "cardamom", "zira", "castor bean", "mustard", "garden cress")] <- "seed"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("beetroot", "carrot", "sweetpotato", "cassava", "taro", "root")] <- "roots"
	d$yield_part[d$crop %in% c("ginger", "turmeric")] <- "rhizome"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "cauliflower"] <- "flowers"
	d$yield_part[d$crop %in% c("cabbage", "kale", "lettuce", "spinach", "khat", "vegetable", "pasture", "gesho", "tea", "tobacco", "rue", "ethiopian basil", "savory", "moringa")] <- "leaves"
	d$yield_part[d$crop %in% c("apple", "avocado", "banana", "chili pepper", "bell pepper", "pepper", "pineapple", "pumpkin", "tomato", "lemon", "mandarin", "mango", "orange", "papaya", "guava", "peach", "soursop", "white sapote", "erect prickly pear", "fruit", "grape", "citron", "pomegranate", "strawberry", "watermelon", "date")] <- "fruit"
	d$yield_part[d$crop %in% c("sugarcane", "enset", "cinnamon")] <- "stems"
	# coffee can be picked (cherries) or shelled (beans)
	i <- which(d$crop == "coffee")
	d$yield_part[i] <- c("fruit", "seed")[match(d$condition[i], c(1, 4))]
	annual <- d$yield_part %in% c("grain", "seed") & !(d$crop %in% c("coffee", "cardamom"))

	# annual crops are planted in the year before the interview
	d$planting_date[which(d$planting_date < "2012-09" & annual)] <- NA

	# farmer-reported yield
	d$harv_kg[which(d$harv_kg <= 0)] <- NA
	yfarmer <- d$harv_kg / area
	yfarmer[which(yfarmer > 10000 & annual)] <- NA
	yfarmer[which(yfarmer < 10 | yfarmer > 100000)] <- NA
	# crop cuts of 16 kg or more of grain or seed on 16 m2
	d$cut_dry[which(d$cut_dry < 10 | (d$cut_dry > 10000 & annual))] <- NA

	d$crop_cut <- !is.na(d$cut_dry)
	d$yield <- ifelse(d$crop_cut, d$cut_dry, yfarmer)
	d$yield_farmer <- ifelse(d$crop_cut, yfarmer, NA)
	d$harvest_date <- ifelse(d$crop_cut, d$cut_date, d$ph_date)
	# before planting: the harvest of an earlier season
	d$harvest_date[which(d$harvest_date < d$planting_date)] <- NA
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

	d$holder_id <- d$parcel_id <- d$field <- d$crop_code <- d$crop_fraction <- d$mixed <- d$stress_pp <- d$stress_ph <- NULL
	d$field_ha <- d$fert_kg <- d$N_kg <- d$P_kg <- d$S_kg <- d$cut_date <- d$cut_dry <- NULL
	d$harv_kg <- d$condition <- d$ph_date <- d$seed_kg <- d$household_id2 <- NULL

	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$country <- "Ethiopia"
	d$currency <- "ETB"
	d$survey_year <- 2013L
	d$season <- "meher"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

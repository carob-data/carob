# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
## slope_class (character): slope of the field as a class (flat, moderate slope, steep slope)
## NEW VALUES
## season: meher

carob_script <- function(path) {

"
Ethiopia: Socioeconomic Survey 2015-2016

The Ethiopia Socioeconomic Survey (ESS) is a collaborative project between the Central Statistics Agency of Ethiopia (CSA) and the World Bank Living Standards Measurement Study - Integrated Surveys on Agriculture (LSMS-ISA) team. ESS 2015/16 is the third wave of the panel that started in 2011/12. Farm households were visited after planting (September and October 2015) and after harvest (February to April 2016). Fields were measured with GPS or rope and compass, and for a sample of fields a crop cut was taken. There was a severe drought in 2015.
"

issues <- "
	Only numeric codes are in the data files. Their meaning is from the World Bank data dictionary, and from the same questions in the 2013-14 survey, which has labels.
	The size of the crop cut is not in the data; it is assumed to be 4 x 4 m, as in the 2013-14 and 2018-19 surveys. Median crop-cut yields of maize, wheat and teff are then close to the farmer-reported yields.
	Crop cuts of cereals, pulses and oilseeds with a yield above 10,000 kg/ha (4 records) were set to NA. The dry weight is larger than the fresh weight in 47 crop cuts; they were kept. There is no dry weight for 141 crop cuts; they were not used.
	The farmer-reported harvest is the estimate in kg given in the survey (ph_s9q05) for amounts in local units. It is NA if it differs more than two times from an amount in kg or quintal (215 records), and for amounts in gram, where the unit and the estimate do not agree. Harvests that were cut but not yet piled, or piled, unshelled and not yet threshed (2,072 records), were not used, because that weight is not the weight of grain.
	Most coffee was 'picked'. This is taken to be cherries, with yield_part 'fruit'. It is 'seed' for shelled coffee, and NA if the condition is not known.
	Farmer-reported yields of cereals, pulses and oilseeds above 10,000 kg/ha (152 records) and of other crops above 100,000 kg/ha (12) were set to NA, and so were farmer-reported yields (59 records) and crop cuts (1) below 10 kg/ha.
	Values per hectare (farmer-reported yield, seed rate, fertilizer) are NA if the area with the crop is smaller than 0.005 ha (50 m2) (7,606 records). Crop-cut yields do not depend on the field area and were kept.
	The GPS area of 6 fields was set to NA because it is above 10 ha while the farmer reported a much smaller field.
	Fertilizer is reported for the field. N, P and S rates are for urea (46% N), DAP (18% N, 20.1% P) and NPS (19% N, 16.6% P, 7% S), and they are NA if another chemical fertilizer was used. Fertilizer amounts above 1,000 kg/ha (294 records) were set to NA.
	Seed rates of cereals, pulses and oilseeds above 1,000 kg/ha (87 records) were set to NA. No seed rate is given for other crops, because it is not clear if the amount refers to seed, seedlings, cuttings or tubers.
	Planting and crop-cut dates are in the Ethiopian calendar and were changed to Gregorian dates. Planting dates after the interview (108 records), before the year 1940 of the Ethiopian calendar (0), or of annual crops more than one year before the survey (0), and crop-cut months outside the harvest season (14), were set to NA.
	The codes 7 and 8 for the cause of crop damage are frost and floods in the post-planting questionnaire, but floods and frost in the post-harvest questionnaire.
	Crop codes 9 and 19 are mung bean and red kidney bean in this survey, but pomegranate and cactus in the earlier surveys.
	The coordinates are those of the enumeration area, displaced by the data providers to protect privacy. A few points near the border are in Sudan or South Sudan because of that; they were kept. There are no coordinates for 13 households.
	This is a panel survey: most households are also in the 2011-12 (doi:10.48529/xr4w-cw07) and 2013-14 (doi:10.48529/td1q-et67) surveys. hhid is the household id of the 2011-12 survey, or household_id2 for farm households that were new in 2013-14, so that it links the three surveys. The households in the 2018-19 survey (doi:10.48529/k739-c548) are a new sample.
"

notes <- "
	One record for each crop on each field (sect4_pp), joined with the field (sect3_pp) by holder, parcel and field, and with the crop cut (sect9a_ph) and harvest (sect9_ph) by holder, parcel, field and crop.
	yield is the dry weight of the 4 x 4 m crop cut (kg x 625) where a crop cut was taken (crop_cut is TRUE), and else the farmer-reported yield. For crop-cut records, the farmer-reported yield is in yield_farmer. The fresh weight of the crop cut is not included.
	field_size is the area of the field times the share of the field with the crop. The area is from GPS, or from rope and compass if there is no GPS area or if the GPS area is smaller than 500 m2 (3,669 fields), because GPS is not precise for small fields. 506 fields were not measured; the farmer-reported area was not used.
	season_constraint is the cause of crop damage reported after harvest, or else the cause reported after planting.
	soil_type and soil_quality are as reported by the farmer for the parcel.
	adm2 and adm3 are the zone and woreda names in the area conversion file for the region, zone and woreda codes; that file does not have all woredas.
	10 records without a known crop (other cash crops) were removed.
	sect12_ph has the harvest of trees and root crops by holder. These harvests are also in sect9_ph by field, and that was used.
	Not processed: farmer-reported field area in local units, amounts of pesticides, cost of seed and fertilizer, extension, fallow history, number of fruit trees, share of crop damaged, start of the harvest, use and sale of the harvest (sect11_ph, sect12_ph), labour, land tenure, land preparation, holder characteristics, and the household, livestock and community modules.
"

	uri <- "doi:10.48529/ampf-7988"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		publication = NA,
		carob_contributor = NA,
		data_organization = "ESS;WB",
		data_citation = "Central Statistical Agency; Living Standards Measurement Study Team. Ethiopia - Socioeconomic Survey 2015-2016. World Bank. https://doi.org/10.48529/ampf-7988",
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

	hhgeo <- read.csv(ff[basename(ff) == "ETH_HouseholdGeovars_y3.csv"], colClasses = "character")
	s2pp <- read.csv(ff[basename(ff) == "sect2_pp_w3.csv"], colClasses = "character")
	s3pp <- read.csv(ff[basename(ff) == "sect3_pp_w3.csv"], colClasses = "character")
	s4pp <- read.csv(ff[basename(ff) == "sect4_pp_w3.csv"], colClasses = "character")
	s9cut <- read.csv(ff[basename(ff) == "sect9a_ph_w3.csv"], colClasses = "character")
	s9ph <- read.csv(ff[basename(ff) == "sect9_ph_w3.csv"], colClasses = "character")
	admin <- read.csv(ff[basename(ff) == "et_local_area_unit_conversion.csv"])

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
		urea = as.numeric(s3pp$pp_s3q16),
		DAP = as.numeric(s3pp$pp_s3q19),
		NPS = as.numeric(s3pp$pp_s3q20a_2),
		unknown = as.numeric(s3pp$pp_s3q20a_7)
	)
	fused <- cbind(s3pp$pp_s3q15, s3pp$pp_s3q18, s3pp$pp_s3q20a_1, s3pp$pp_s3q20a) %in% "1"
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
	ilift <- c("gravity", "treadle pump", "motorized pump", "manual")[match(s3pp$pp_s3q13b, 1:4)]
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
		irrigation_lifting = ilift,
		fertilizer_used = ftype != "none",
		fertilizer_type = ftype,
		fert_kg = rowSums(famnt),
		N_kg = famnt[,1] * 0.46 + famnt[,2] * 0.18 + famnt[,3] * 0.19,
		P_kg = famnt[,2] * 0.201 + famnt[,3] * 0.166,
		S_kg = famnt[,3] * 0.07,
		OM_used = omtype != "none",
		OM_type = omtype
	)
	# composition of the other fertilizer is not known
	i <- which(fused[,4])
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
	# the crop code links the files. A few crop names are missing or do not match the code
	i <- which(s4pp$pp_s4q01_a != "")
	crop_names <- tapply(s4pp$pp_s4q01_a[i], s4pp$crop_code[i], function(x) names(which.max(table(x))))
	crop <- carobiner::replace_values(tolower(crop_names[as.character(s4pp$crop_code)]), crop_from, crop_to, must_have = FALSE)
	# household_id is the id in the 2011-12 survey; new households do not have one
	i <- which(is.na(s4pp$household_id) | s4pp$household_id == "")
	s4pp$household_id[i] <- s4pp$household_id2[i]


	# kg and gram
	seed_kg <- rowSums(cbind(as.numeric(s4pp$pp_s4q11b_a), as.numeric(s4pp$pp_s4q11b_b) / 1000), na.rm = TRUE)
	seed_kg[which(seed_kg <= 0)] <- NA
	# tree crops: number of seedlings
	seed_kg[which(s4pp$pp_s4q13 == "1")] <- NA

	# Ethiopian months. 1 is September, 13 is Pagume (early September)
	pm <- as.integer(s4pp$pp_s4q12_a)
	py <- as.integer(s4pp$pp_s4q12_b)
	# impossible years
	py[which(py < 1940 | py > 2008)] <- NA
	pm[which(!(pm %in% 1:13))] <- NA
	# Ethiopian year to Gregorian year
	gy <- py + ifelse(pm < 5, 7, 8)
	gm <- c(9:12, 1:9)[pm]
	pdate <- paste0(gy, "-", formatC(gm, width = 2, flag = "0"))
	pdate[is.na(pm) | is.na(py)] <- NA
	# after the interview (September and October 2015)
	pdate[which(pdate > "2015-10")] <- NA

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
	# Ethiopian day and month of 2008. 1 Meskerem 2008 is 12 September 2015
	cday <- as.numeric(s9cut$ph_s9q02_a)
	cmonth <- as.numeric(s9cut$ph_s9q02_b)
	cdate <- as.Date("2015-09-12") + (cmonth - 1) * 30 + (cday - 1)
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
	# last month of harvest, up to the interview (February to April 2016)
	hm <- as.integer(s9ph$ph_s9q07_b)
	hm[!(hm %in% 1:13)] <- NA
	hyear <- ifelse(hm %in% 5:8, 2016, 2015)
	hdate <- paste0(hyear, "-", formatC(c(9:12, 1:9)[hm], width = 2, flag = "0"))
	hdate[is.na(hm)] <- NA
	# estimate of the harvest in kg, for each unit
	harv_kg <- as.numeric(s9ph$ph_s9q05)
	qty <- as.numeric(s9ph$ph_s9q04_a)
	unit <- as.integer(s9ph$ph_s9q04_b)
	# estimate does not agree with the amount in kg or quintal (100 kg)
	ratio <- harv_kg / (qty * c(1, 100)[match(unit, c(1, 3))])
	i <- which(ratio > 2 | ratio < 0.5)
	harv_kg[i] <- NA
	# gram: the unit and the estimate do not agree
	harv_kg[which(unit == 2)] <- NA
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
	d$planting_date[which(d$planting_date < "2014-09" & annual)] <- NA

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
	d$survey_year <- 2015L
	d$season <- "meher"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

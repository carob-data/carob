# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: pine
# fertilizer_type: nitrate, phosphate, potash, mixed

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Uganda - National Panel Survey 2011-2012

The overall objective of the UNPS Program is to collect high quality data on key outcome indicators such as poverty, service delivery, governance and employment among others; to monitor Government's development programmes like the NDP and the JAF among others on an annual basis. The specific objectives of the survey are: - To provide information required for monitoring the NDP and other development objectives like the JAF, MDGs as well as specific programs such as the National Agricultural Advisory Services (NAADS) among others. - To provide high quality nationally representative information on income dynamics at the household level as well as annual consumption expenditure estimates to monitor poverty in years between the Uganda National Household Surveys (UNHS) - To supply regular data on agriculture in order to characterize and monitor the performance of the agricultural sector.
"

	issues <- "
	Harvests of maize on the cob, beans in pods and other unthreshed grain and seed crops give no yield (3,365 harvests).
	These include 1,417 harvests of beans in pods and 1,611 of maize on the cob.
	Harvests of dried roots and tubers (324, mostly cassava) give no yield, because other harvests are fresh.
	The kg per unit is from the respondents and differs between households for the same unit.
	No yield if that weight can not be right (106 harvests), e.g. a 100 kg sack of 1 kg.
	Yields set to NA: 174 that are too high and 17 below 10 kg/ha (limits in the notes).
	The nutrient content of the fertilizers ('nitrate', 'mixed', etc.) is not known; N, P and K are NA if they were used.
	Beans are assumed to be common bean; the questionnaire does not name the species.
	The year of harvest is not reported. It was assumed to be 2011, or 2012 for January to June in the second season.
	The planting year is a code (1 or 2) without a label. 2 was used as 2011; 1 (2010 or before) gives NA.
	The end month of the harvest is missing for most of the second season.
	59 households with crops are not in the household file; they have no location.
	552 records have no coordinates and no usable district.
"

	notes <- "
	One record for each crop on each plot in each season (sections 4A and 4B).
	Section A is the first season of 2011 and section B the second season of 2011; survey_year is the year of the season.
	Yield of perennial crops (banana, coffee, cassava) is the harvest in that season, not in a year.
	Areas are in acres (1 acre is 0.4046863 ha). field_size is the plot; yield uses the share of the plot with the crop.
	Plot areas above 100 acres or more than twice the parcel were set to NA (18 records).
	Values per ha are NA if the crop area is below 0.005 ha (54 records).
	Harvests in kg and in local units with the reported weight of the unit were added for each crop, plot and season.
	Yield is NA if one of the harvests can not be used. Harvests of 0 kg are NA.
	Highest yields: 10,000 kg/ha for grain, seed, cotton and leaves (not cabbage), 30,000 for coffee cherries, 100,000 for others.
	Groundnut in the shell and paddy rice were kept.
	Coffee is dry beans (yield_part is seed) or cherries, fresh or dry (yield_part is fruit; 663 yields).
	variety is the type of banana (cooking, beer or sweet).
	Fertilizer and organic matter are reported for the plot and divided by the plot area.
	seed_rate is only for grain and seed crops with seed in units of a stated weight; above 1,000 kg/ha is NA.
	crop_price is the value divided by the amount sold, if sold in kg or in the unit of the harvest.
	Pesticide use only has the main type; the other types are NA.
	Newer districts were matched to the GADM 4.1 district that they were part of. location is the parish and the reported district.
	Coordinates are displaced by the data providers. District centroids are used if they are missing (102 records).
	Names of 'other' crops were matched to a crop where they are clear (e.g. choroko is mung bean, gonja is plantain); the others were removed.
	NOT PROCESSED: erosion, burning before planting, seed cost, crop losses after harvest, pesticide amounts, labor, use of the harvest, livestock and household sections.
"

	uri <- "doi:10.48529/wjg5-bg56"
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
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	r2a <- read.csv(ff[basename(ff) == "AGSEC2A.csv"], na.strings = c("", "NA"))
	r2b <- read.csv(ff[basename(ff) == "AGSEC2B.csv"], na.strings = c("", "NA"))
	r3a <- read.csv(ff[basename(ff) == "AGSEC3A.csv"], na.strings = c("", "NA"))
	r3b <- read.csv(ff[basename(ff) == "AGSEC3B.csv"], na.strings = c("", "NA"))
	r4a <- read.csv(ff[basename(ff) == "AGSEC4A.csv"], na.strings = c("", "NA"))
	r4b <- read.csv(ff[basename(ff) == "AGSEC4B.csv"], na.strings = c("", "NA"))
	r5a <- read.csv(ff[basename(ff) == "AGSEC5A.csv"], na.strings = c("", "NA"))
	r5b <- read.csv(ff[basename(ff) == "AGSEC5B.csv"], na.strings = c("", "NA"))
	rh <- read.csv(ff[basename(ff) == "GSEC1.csv"], na.strings = c("", "NA"))
	rg <- read.csv(ff[basename(ff) == "UNPS_Geovars_1112.csv"], na.strings = c("", "NA"))

### parcels
	d2 <- rbind(
		data.frame(
			hhid = as.character(r2a$HHID),
			parcel = r2a$parcelID,
			gps = r2a$a2aq4,
			farmer = r2a$a2aq5,
			tenure = r2a$a2aq7,
			soil = r2a$a2aq16,
			quality = r2a$a2aq17,
			water = r2a$a2aq18,
			topo = r2a$a2aq19
		),
		data.frame(
			hhid = as.character(r2b$HHID),
			parcel = r2b$parcelID,
			gps = r2b$a2bq4,
			farmer = r2b$a2bq5,
			tenure = r2b$a2bq7,
			soil = r2b$a2bq14,
			quality = r2b$a2bq15,
			water = r2b$a2bq16,
			topo = r2b$a2bq17
		)
	)
	d2 <- d2[!duplicated(d2[, c("hhid", "parcel")]), ]
	d2$parcel_acres <- pmax(d2$gps, d2$farmer, na.rm = TRUE)
	d2$land_tenure <- c("freehold", "leasehold", "mailo", "customary")[match(d2$tenure, 1:4)]
	d2$irrigated <- d2$water == 1
	d2$soil_texture <- c("sandy loam", "sandy clay loam", "clay")[match(d2$soil, 1:3)]
	d2$soil_quality <- c("good", "fair", "poor")[match(d2$quality, 1:3)]
	d2$slope_class <- c("flat", "gentle slope", "steep slope")[match(d2$topo, 2:4)]
	d2 <- d2[, setdiff(names(d2), c("gps", "farmer", "tenure", "soil", "quality", "water", "topo"))]

### inputs on the plots
	d3 <- rbind(
		data.frame(
			season = "first",
			hhid = as.character(r3a$HHID),
			parcel = r3a$parcelID,
			plot = r3a$plotID,
			om = r3a$a3aq4,
			om_kg = r3a$a3aq5,
			om_source = r3a$a3aq12,
			fert = r3a$a3aq13,
			fert_type = r3a$a3aq14,
			fert_kg = r3a$a3aq15,
			pest = r3a$a3aq22,
			pest_type = r3a$a3aq23
		),
		data.frame(
			season = "second",
			hhid = as.character(r3b$HHID),
			parcel = r3b$parcelID,
			plot = r3b$plotID,
			om = r3b$a3bq4,
			om_kg = r3b$a3bq5,
			om_source = r3b$a3bq12,
			fert = r3b$a3bq13,
			fert_type = r3b$a3bq14,
			fert_kg = r3b$a3bq15,
			pest = r3b$a3bq22,
			pest_type = r3b$a3bq23
		)
	)
	d3 <- d3[!duplicated(d3[, c("season", "hhid", "parcel", "plot")]), ]
	d3$OM_used <- d3$om == 1
	d3$OM_type <- c("farmyard manure", "crop residue")[match(d3$om_source, 1:2)]
	d3$OM_type[is.na(d3$OM_type)] <- "unknown"
	d3$OM_type[!d3$OM_used] <- "none"
	d3$OM_type[is.na(d3$OM_used)] <- NA
	d3$om_kg[which(!d3$OM_used)] <- 0
	d3$fertilizer_used <- d3$fert == 1
	d3$fertilizer_type <- c("nitrate", "phosphate", "potash", "mixed")[match(d3$fert_type, 1:4)]
	d3$fertilizer_type[which(d3$fertilizer_used & is.na(d3$fertilizer_type))] <- "unknown"
	d3$fertilizer_type[which(!d3$fertilizer_used)] <- "none"
	d3$fert_kg[which(!d3$fertilizer_used)] <- 0
	d3$pesticide_used <- d3$pest == 1
	# only the main type is reported
	d3$insecticide_used <- d3$pest_type == 1
	d3$insecticide_used[which(d3$pest_type != 1)] <- NA
	d3$insecticide_used[which(!d3$pesticide_used)] <- FALSE
	d3$fungicide_used <- d3$pest_type == 3
	d3$fungicide_used[which(d3$pest_type != 3)] <- NA
	d3$fungicide_used[which(!d3$pesticide_used)] <- FALSE
	d3 <- d3[, setdiff(names(d3), c("om", "om_source", "fert", "fert_type", "pest", "pest_type"))]

### crops on the plots
	d <- rbind(
		data.frame(
			season = "first",
			survey_year = 2011L,
			hhid = as.character(r4a$HHID),
			parcel = r4a$parcelID,
			plot = r4a$plotID,
			code = r4a$cropID,
			other = tolower(trimws(r4a$Crop_Other1)),
			acres = r4a$a4aq7,
			stand = r4a$a4aq8,
			percent = r4a$a4aq9,
			seed_qty = r4a$a4aq11a,
			seed_unit = r4a$a4aq11b,
			seed_type = r4a$a4aq13,
			plant_month = r4a$Crop_Planted_Month,
			plant_year = r4a$Crop_Planted_Year
		),
		data.frame(
			season = "second",
			survey_year = 2011L,
			hhid = as.character(r4b$HHID),
			parcel = r4b$parcelID,
			plot = r4b$plotID,
			code = r4b$cropID,
			other = tolower(trimws(r4b$Crop_Other2)),
			acres = r4b$a4bq7,
			stand = r4b$a4bq8,
			percent = r4b$a4bq9,
			seed_qty = r4b$a4bq11a,
			seed_unit = r4b$a4bq11b,
			seed_type = r4b$a4bq13,
			plant_month = r4b$Crop_Planted_Month2,
			plant_year = r4b$Crop_Planted_Year2
		)
	)

	crops <- data.frame(
		code = c(
			111, 112, 120, 130, 141, 150, 210, 221, 222, 223, 224, 310, 320, 330,
			340, 410, 420, 430, 440, 450, 460, 470, 480, 490, 510, 520, 530, 610,
			620, 630, 640, 650, 700, 710, 720, 741, 742, 744, 750, 760, 770, 780,
			790, 810, 811, 812, 820, 830, 840, 850, 860, 870, 880
		),
		crop = c(
			"wheat", "barley", "rice", "maize", "finger millet", "sorghum", "common bean", "pea", "cowpea",
			"pigeon pea", "chickpea", "groundnut", "soybean", "sunflower", "sesame", "cabbage", "tomato", "carrot",
			"onion", "pumpkin", "amaranth", "eggplant", "cucumber", "bell pepper", "sugarcane", "cotton", "tobacco",
			"potato", "sweetpotato", "cassava", "yam", "taro", "orange", "papaya", "pineapple", "banana",
			"banana", "banana", "mango", "jackfruit", "avocado", "passion fruit", "watermelon", "coffee", "arabica coffee",
			"robusta coffee", "cocoa", "tea", "ginger", "turmeric", "oil palm", "vanilla", "black wattle"
		),
		part = c(
			"grain", "grain", "grain", "grain", "grain", "grain", "seed", "seed", "seed", "seed", "seed", "seed",
			"seed", "seed", "seed", "leaves", "fruit", "roots", "bulbs", "fruit", "leaves", "fruit", "fruit", "fruit",
			"stems", "bolls", "leaves", "tubers", "roots", "roots", "tubers", "roots", "fruit", "fruit", "fruit", "fruit",
			"fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "seed", "seed", "seed", "seed", "leaves",
			"rhizome", "rhizome", "fruit", "fruit", "none"
		)
	)
	i <- match(d$code, crops$code)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$part[i]
	d$variety <- c("cooking banana", "beer banana", "sweet banana")[match(d$code, c(741, 742, 744))]
	# names given for "other" crops
	others <- data.frame(
		name = c(
			"cucumber", "local cucumbus", "bull rash", "bullrush", "water melon", "water  melon", "choroko", "chirukoka\\choroko",
			"green gram", "green paper", "millet", "gonja", "green peas", "irish potatoes", "okra", "ocra",
			"aloevera", "apples", "buga", "bugga", "niimu", "ntula", "oranges", "other yam",
			"balugu", "passion fruit", "pawpaws", "jackfruit", "pine trees", "pumpkins", "red pepper", "redpepper",
			"sisal", "sukuma wicky", "sukumawiki"
		),
		crop = c(
			"cucumber", "cucumber", "pearl millet", "pearl millet", "watermelon", "watermelon", "mung bean", "mung bean",
			"mung bean", "bell pepper", "millet", "plantain", "pea", "potato", "okra", "okra",
			"aloe vera", "apple", "amaranth", "amaranth", "lemon", "african eggplant", "orange", "yam",
			"yam", "passion fruit", "papaya", "jackfruit", "pine", "pumpkin", "chili pepper", "chili pepper",
			"sisal", "kale", "kale"
		),
		part = c(
			"fruit", "fruit", "grain", "grain", "fruit", "fruit", "seed", "seed", "seed", "fruit", "grain", "fruit",
			"seed", "tubers", "fruit", "fruit", "leaves", "fruit", "leaves", "leaves", "fruit", "fruit", "fruit", "tubers",
			"tubers", "fruit", "fruit", "fruit", "wood", "fruit", "fruit", "fruit", "leaves", "leaves", "leaves"
		)
	)
	i <- match(d$other, others$name)
	j <- which(d$code == 890 & !is.na(i))
	d$crop[j] <- others$crop[i[j]]
	d$yield_part[j] <- others$part[i[j]]

	d$intercropped <- d$stand == 2
	d$intercrops <- "none"
	d$intercrops[which(d$intercropped | is.na(d$intercropped))] <- NA
	pkey <- paste(d$season, d$hhid, d$parcel, d$plot)
	pcrops <- tapply(d$crop, pkey, unique)
	for (i in which(d$intercropped & pkey %in% pkey[duplicated(pkey)])) {
		oth <- setdiff(pcrops[[pkey[i]]], c(d$crop[i], NA))
		if (length(oth) > 0) d$intercrops[i] <- paste(sort(oth), collapse = ";")
	}
	# no crop identified, or fallow, pasture and trees
	d <- d[!is.na(d$crop), ]

	d$intercrop_fraction <- ifelse(d$stand == 1, 1, d$percent / 100)
	d$intercrop_fraction[which(d$intercrop_fraction <= 0 | d$intercrop_fraction > 1)] <- NA
	d$variety_type <- c("local", "improved")[match(d$seed_type, 1:2)]
	annual <- d$yield_part %in% c("grain", "seed") & !(d$crop %in% c("coffee", "arabica coffee", "robusta coffee", "cocoa"))
	# 2 is 2011, 1 is 2010 or before
	year <- ifelse(d$plant_year == 2, 2011, NA)
	d$planting_date <- ifelse(is.na(year) | !(d$plant_month %in% 1:12), NA, paste0(year, "-", formatC(d$plant_month, width = 2, flag = "0")))
	# too long ago for an annual crop
	d$planting_date[which(annual & year < d$survey_year - 1)] <- NA
	# kg, g, sacks, tins and baskets of a stated weight
	d$seed_kg <- d$seed_qty * c(1, 0.001, 120, 100, 80, 50, 2, 1, 0.5, 20, 10, 5, 2)[match(d$seed_unit, c(1, 2, 9:12, 29:31, 37:40))]
	d$seed_kg[!annual] <- NA

### harvest
	d5 <- rbind(
		data.frame(
			season = "first",
			hhid = as.character(r5a$HHID),
			parcel = r5a$parcelID,
			plot = r5a$plotID,
			code = r5a$cropID,
			immature = r5a$a5aq5_2,
			qty = r5a$a5aq6a,
			state = r5a$a5aq6b,
			unit = r5a$a5aq6c,
			factor = r5a$a5aq6d,
			month = r5a$a5aq6f,
			year = NA,
			sold = r5a$a5aq7a,
			sold_unit = r5a$a5aq7c,
			value = r5a$a5aq8,
			loss = r5a$a5aq22
		),
		data.frame(
			season = "second",
			hhid = as.character(r5b$HHID),
			parcel = r5b$parcelID,
			plot = r5b$plotID,
			code = r5b$cropID,
			immature = r5b$a5bq5_2,
			qty = r5b$a5bq6a,
			state = r5b$a5bq6b,
			unit = r5b$a5bq6c,
			factor = r5b$a5bq6d,
			month = r5b$a5bq6f,
			year = NA,
			sold = r5b$a5bq7a,
			sold_unit = r5b$a5bq7c,
			value = r5b$a5bq8,
			loss = r5b$a5bq22
		)
	)
	# the year of the harvest is not reported
	d5$year <- ifelse(d5$season == "first", 2011, ifelse(d5$month > 6, 2011, 2012))
	d5$month[which(d5$season == "first" & d5$month < 4)] <- NA
	# records that were entered twice
	d5 <- unique(d5)
	ok <- d5$month %in% 1:12 & d5$year %in% 2011:2012
	d5$harvest_date <- ifelse(ok, paste0(d5$year, "-", formatC(d5$month, width = 2, flag = "0")), NA)
	d5$season_constraint <- c("pests", "wild animals", "flood", "drought", "hail", "other")[match(d5$loss, c(1:5, 6))]
	loss <- d5[!is.na(d5$season_constraint), c("season", "hhid", "parcel", "plot", "code", "season_constraint")]
	loss <- loss[!duplicated(loss[, 1:5]), ]

	d5 <- d5[which(d5$qty > 0 & !(d5$immature %in% 1)), ]
	# weight of the unit in kg
	i <- which(d5$unit == 1)
	d5$factor[i] <- ifelse(is.na(d5$factor[i]) | d5$factor[i] == 1, 1, NA)
	# a sack of 120, 100, 80 or 50 kg with a weight that is far off
	sack <- c(120, 100, 80, 50)[match(d5$unit, 9:12)]
	d5$factor[which(d5$factor < 0.1 * sack | d5$factor > 2 * sack)] <- NA
	d5$factor[which(d5$factor <= 0 | d5$factor > 250)] <- NA
	d5$kg <- d5$qty * d5$factor

	# state: 11-14 green, 20-24 fresh, 31-35 dry at harvest, 40-45 dried after the harvest
	# with stalks: 11, 21, 31, 41; grain: 35, 45; not specified: 20, 40; else in the shell, cob, pod or husk
	crop5 <- crops$crop[match(d5$code, crops$code)]
	threshed <- d5$state %in% c(35, 45)
	i <- crop5 %in% crops$crop[crops$part %in% c("grain", "seed")] & !(crop5 %in% c("rice", "groundnut", "coffee", "arabica coffee", "robusta coffee"))
	d5$kg[i & !threshed] <- NA
	d5$kg[crop5 %in% c("rice", "groundnut") & d5$state %in% c(11, 21, 31, 41)] <- NA
	# dried roots and tubers
	d5$kg[crop5 %in% c("cassava", "sweetpotato", "potato", "yam", "taro") & d5$state %in% 31:45] <- NA
	# coffee: dry beans (seed) or cherries (fruit)
	coffee <- crop5 %in% c("coffee", "arabica coffee", "robusta coffee")
	d5$kg[coffee & (d5$state == 40 | is.na(d5$state))] <- NA
	d5$cherry <- coffee & !threshed

	d5$sold_kg <- ifelse(d5$sold_unit %in% 1, d5$sold, ifelse(d5$sold_unit == d5$unit, d5$sold * d5$factor, NA))
	i <- which(!(d5$sold_kg > 0 & d5$value > 0) | is.na(d5$sold_kg) | is.na(d5$value) | is.na(d5$kg))
	d5$sold_kg[i] <- d5$value[i] <- 0

	# all harvests of a crop on a plot in a season. NA if one of them can not be used
	key <- c("season", "hhid", "parcel", "plot", "code")
	h <- aggregate(d5[, c("kg", "sold_kg", "value")], d5[, key], sum)
	hc <- aggregate(d5["cherry"], d5[, key], mean)
	hd <- aggregate(d5["harvest_date"], d5[, key], max)
	h <- merge(merge(h, hc, by = key), hd, by = key)
	h$kg[h$cherry > 0 & h$cherry < 1] <- NA
	h$crop_price <- ifelse(h$sold_kg > 0, h$value / h$sold_kg, NA)
	h$crop_price[which(h$crop_price < 20 | (h$crop_price > 20000 & h$code != 870))] <- NA

	d <- merge(d, h[, c(key, "kg", "cherry", "harvest_date", "crop_price")], by = key, all.x = TRUE)
	d <- merge(d, loss, by = key, all.x = TRUE)
	d <- merge(d, d3, by = c("season", "hhid", "parcel", "plot"), all.x = TRUE)
	d <- merge(d, d2, by = c("hhid", "parcel"), all.x = TRUE)
	d$yield_part[which(d$cherry == 1)] <- "fruit"
	# the harvest can not be divided over records of the same crop on the same plot
	dkey <- do.call(paste, d[, key])
	d$kg[dkey %in% dkey[duplicated(dkey)]] <- NA

	acres <- d$acres
	# larger than the parcel
	acres[which(acres <= 0 | acres > 100 | (acres > 2 * d$parcel_acres))] <- NA
	d$field_size <- acres * 0.4046863
	area <- d$field_size * d$intercrop_fraction
	# no values per ha for very small areas
	area[which(area < 0.005)] <- NA
	field_ha <- d$field_size
	field_ha[which(field_ha < 0.005)] <- NA

	d$yield <- d$kg / area
	coffee <- d$crop %in% c("coffee", "arabica coffee", "robusta coffee")
	d$yield[which(d$yield > 30000 & coffee)] <- NA
	d$yield[which(d$yield > ifelse(d$yield_part %in% c("grain", "seed", "bolls") | (d$yield_part == "leaves" & d$crop != "cabbage"), 10000, 100000))] <- NA
	d$yield[which(d$yield < 10)] <- NA
	d$yield_isfresh <- TRUE
	d$crop_cut <- FALSE
	d$seed_rate <- d$seed_kg / area
	d$seed_rate[which(d$seed_rate <= 0 | d$seed_rate > 1000)] <- NA
	d$fertilizer_amount <- d$fert_kg / field_ha
	d$fertilizer_amount[which(d$fertilizer_amount > 1000)] <- NA
	# the composition of the fertilizers is not known
	d$N_fertilizer <- ifelse(d$fertilizer_used, NA, 0)
	d$P_fertilizer <- d$K_fertilizer <- d$N_fertilizer
	d$OM_amount <- d$om_kg / field_ha
	d$OM_amount[which(d$OM_amount > 100000)] <- NA
	d$planting_date[which(d$planting_date > d$harvest_date)] <- NA

### location
	dh <- data.frame(
		hhid = as.character(rh$HHID),
		district = toupper(trimws(rh$h1aq1)),
		parish = carobiner::fix_name(rh$h1aq4, "title"),
		urban = rh$urban
	)
	# newer districts and the GADM (4.1) district that they were part of
	new_district <- data.frame(
		district = c(
			"ALEBTONG", "AMOLATAR", "AMUDAT", "AMURIA", "AMURU", "BUDAKA", "BUDUDA", "BUHWEJU",
			"BUIKWE", "BUKEDEA", "BUKOMANSIMBI", "BUKWO", "BULAMBULI", "BULIISA", "BUTALEJA", "BUVUMA",
			"BUYENDE", "DOKOLO", "GOMBA", "IBANDA", "ISINGIRO", "KAABONG", "KALANGA", "KALIRO",
			"KALUNGU", "KIBAALE", "KIBUKU", "KIRUHURA", "KIRYANDONGO", "KOBOKO", "KOLE", "KYANKWANZI",
			"KYEGEGWA", "LAMWO", "LUUKA", "LUWEERO", "LWENGO", "LYANTONDE", "MANAFWA", "MARACHA",
			"MITOOMA", "MITYANA", "NAKASEKE", "NAMAYINGO", "NAMUTUMBA", "NAPAK", "NGORA", "NTOROKO",
			"OTUKE", "OYAM", "RUBIRIZI", "SERERE", "SHEEMA", "SSEMBABULE", "ZOMBO"
		),
		adm1 = c(
			"Lira", "Lira", "Nakapiripirit", "Katakwi", "Gulu", "Pallisa", "Mbale", "Bushenyi",
			"Mukono", "Kumi", "Masaka", "Kapchorwa", "Sironko", "Masindi", "Tororo", "Mukono",
			"Kamuli", "Lira", "Mpigi", "Mbarara", "Mbarara", "Kotido", "Kalangala", "Kamuli",
			"Masaka", "Kibale", "Pallisa", "Mbarara", "Masindi", "Arua", "Apac", "Kiboga",
			"Kyenjojo", "Kitgum", "Iganga", "Luwero", "Masaka", "Rakai", "Mbale", "Arua",
			"Bushenyi", "Mubende", "Luwero", "Bugiri", "Iganga", "Moroto", "Kumi", "Bundibugyo",
			"Lira", "Apac", "Bushenyi", "Soroti", "Bushenyi", "Sembabule", "Nebbi"
		)
	)
	i <- match(dh$district, new_district$district)
	dh$adm1 <- ifelse(is.na(i), carobiner::fix_name(dh$district, "title"), new_district$adm1[i])
	dh$location <- ifelse(is.na(dh$parish), carobiner::fix_name(dh$district, "title"), paste0(dh$parish, ", ", carobiner::fix_name(dh$district, "title")))
	dh$location[is.na(dh$district)] <- NA
	geo <- data.frame(
		hhid = as.character(rg$HHID),
		longitude = rg$lon_mod,
		latitude = rg$lat_mod
	)
	geo <- geo[!is.na(geo$longitude), ]
	d <- merge(d, dh, by = "hhid", all.x = TRUE)
	d <- merge(d, geo, by = "hhid", all.x = TRUE)
	d$geo_from_source <- !is.na(d$longitude)
	# coordinates are displaced: up to 2 km (urban) and 5 km (rural; 10 km for 1%)
	d$geo_uncertainty <- ifelse(d$urban %in% 1, 2000, 10000)
	# district centroids for households without coordinates
	centroid <- data.frame(
		adm1 = c(
			"Apac", "Bundibugyo", "Bushenyi", "Kabarole", "Kasese", "Kiboga", "Masindi", "Mpigi",
			"Mubende", "Mukono", "Ntungamo", "Rakai"
		),
		longitude = c(
			32.6228, 30.1316, 30.1637, 30.2649, 30.0078, 31.7515, 31.85, 31.9068, 31.706, 32.9169, 30.3032, 31.2495
		),
		latitude = c(
			2.1181, 0.8068, -0.4236, 0.6239, 0.1386, 0.9875, 1.8491, 0.1411, 0.5168, 0.4623, -0.9538, -0.515
		),
		radius = c(
			79000, 59000, 57000, 50000, 50000, 59000, 71000, 68000, 85000, 91000, 39000, 80000
		)
	)
	i <- match(d$adm1, centroid$adm1)
	i[d$geo_from_source] <- NA
	j <- which(!is.na(i))
	d$longitude[j] <- centroid$longitude[i[j]]
	d$latitude[j] <- centroid$latitude[i[j]]
	d$geo_uncertainty[j] <- centroid$radius[i[j]]
	d$geo_source <- NA_character_
	d$geo_source[j] <- "GADM 4.1, adm1"
	d$geo_uncertainty[is.na(d$longitude)] <- NA
	d$geo_from_source[is.na(d$longitude)] <- NA

	d$field_id <- paste(d$parcel, d$plot, sep = "-")
	d$trial_id <- "1"
	d$country <- "Uganda"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$currency <- "UGX"
	d <- d[, setdiff(names(d), c(
		"parcel", "plot", "code", "acres", "stand", "percent", "seed_type", "kg", "cherry", "fert_kg",
		"om_kg", "parcel_acres", "district", "parish", "urban", "other", "seed_qty", "seed_unit", "seed_kg", "plant_month",
		"plant_year"
	))]
	# one record of a plot that was entered three times
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

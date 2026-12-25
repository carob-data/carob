# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fertilizer_type: nitrate, phosphate, potash, mixed

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Uganda - National Panel Survey 2015-2016

The UNPS aims at producing annual estimates in key policy areas; and providing a platform for experimenting with and assessing national policies and programs. Explicitly, the objectives of the UNPS include: 1. To provide information required for monitoring the National Development Strategy, of major programs such as National Agricultural Advisory Services (NAADS) and General Budget Support, and also to provide information for the compilation of the National Accounts (e.g. agricultural production); 2. To provide high quality nationally representative information on income dynamics at the household level as well as information on service delivery and consumption expenditure estimates annually; to monitor poverty and service outcomes in interim years of other national survey efforts, such as the Uganda National Household Survey (UNHS), Uganda Demographic and Health Survey (UDHS) and National Service Delivery Surveys (NSDS); 3. To provide a framework for low-cost experimentation with different policy interventions to e.g. reduce teacher absenteeism, improve ante-natal and post-natal care, and assess the effect of subsidies on agricultural inputs among others; 4. To provide a framework for policy oriented analysis and capacity building substantiated with the UGDR and support to other research which feed into the Annual Policy Implementation Review; and 5. To facilitate randomized impact evaluations of interventions whose effects cannot currently be readily assessed through the existing system of national household surveys.
"

	issues <- "
	Harvests of maize on the cob, beans in pods and other unthreshed grain and seed crops give no yield (3,423 harvests).
	These include 1,515 harvests of beans in pods and 1,658 of maize on the cob.
	Harvests of dried roots and tubers (289, mostly cassava) give no yield, because other harvests are fresh.
	The kg per unit is from the respondents and differs between households for the same unit.
	No yield if that weight can not be right (43 harvests), e.g. a 100 kg sack of 1 kg.
	Yields set to NA: 110 that are too high and 10 below 10 kg/ha (limits in the notes).
	The nutrient content of the fertilizers ('nitrate', 'mixed', etc.) is not known; N, P and K are NA if they were used.
	Beans are assumed to be common bean; the questionnaire does not name the species.
	The value of sales appears to be in 100 UGX (maize at 4 per kg; 500 UGX/kg in the 2013-14 survey). It was multiplied by 100.
"

	notes <- "
	One record for each crop on each plot in each season (sections 4A and 4B).
	Section A is the second season of 2014 and section B the first season of 2015; survey_year is the year of the season.
	Yield of perennial crops (banana, coffee, cassava) is the harvest in that season, not in a year.
	Areas are in acres (1 acre is 0.4046863 ha). field_size is the plot; yield uses the share of the plot with the crop.
	Plot areas above 100 acres or more than twice the parcel were set to NA (36 records).
	Values per ha are NA if the crop area is below 0.005 ha (148 records).
	Harvests in kg and in local units with the reported weight of the unit were added for each crop, plot and season.
	Yield is NA if one of the harvests can not be used. Harvests of 0 kg are NA.
	Highest yields: 10,000 kg/ha for grain, seed, cotton and leaves (not cabbage), 30,000 for coffee cherries, 100,000 for others.
	Groundnut in the shell and paddy rice were kept.
	Coffee is dry beans (yield_part is seed) or cherries, fresh or dry (yield_part is fruit; 486 yields).
	variety is the type of banana (cooking, beer or sweet).
	Fertilizer and organic matter are reported for the plot and divided by the plot area.
	Fertilizer amounts above 1,000 kg/ha (5 records) were set to NA.
	seed_rate is only for grain and seed crops with seed in units of a stated weight; above 1,000 kg/ha is NA.
	crop_price is the value divided by the amount sold, if sold in kg or in the unit of the harvest.
	Pesticide use only has the main type; the other types are NA.
	Newer districts were matched to the GADM 4.1 district that they were part of. location is the parish and the reported district.
	Coordinates are displaced by the data providers. District centroids are used if they are missing (389 records).
	Harvest months run from 1 (January 2014) to 27 (March 2016).
	Planting year codes 2 to 16 are 2001 to 2015; code 1 (2000 or before) gives NA.
	Names of 'other' crops were matched to a crop where they are clear (e.g. sukuma is kale, ntula is african eggplant); the others were removed.
	NOT PROCESSED: erosion, burning before planting, seed cost, crop losses after harvest, pesticide amounts, labor, use of the harvest, livestock and household sections.
"

	uri <- "doi:10.48529/hm2z-2k12"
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

	r2a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC2A.dta"], unlabel = FALSE))
	r2b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC2B.dta"], unlabel = FALSE))
	r3a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC3A.dta"], unlabel = FALSE))
	r3b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC3B.dta"], unlabel = FALSE))
	r4a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC4A.dta"], unlabel = FALSE))
	r4b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC4B.dta"], unlabel = FALSE))
	r5a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC5A.dta"], unlabel = FALSE))
	r5b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC5B.dta"], unlabel = FALSE))
	rh <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "AGSEC1.dta"], unlabel = FALSE))
	rg <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "unps_geovars_2015_16.dta"], unlabel = FALSE))

### parcels
	d2 <- rbind(
		data.frame(
			hhid = as.character(r2a$hhid),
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
			hhid = as.character(r2b$hhid),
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
			season = "second",
			hhid = as.character(r3a$hhid),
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
			season = "first",
			hhid = as.character(r3b$hhid),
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
			season = "second",
			survey_year = 2014L,
			hhid = as.character(r4a$hhid),
			parcel = r4a$parcelID,
			plot = r4a$plotID,
			code = r4a$cropID,
			other = tolower(trimws(r4a$cropID_other)),
			acres = r4a$a4aq7,
			stand = r4a$a4aq8,
			percent = r4a$a4aq9,
			seed_qty = r4a$a4aq11a,
			seed_unit = r4a$a4aq11b,
			seed_type = r4a$a4aq13,
			plant_month = r4a$a4aq9_1,
			plant_year = r4a$a4aq9_2
		),
		data.frame(
			season = "first",
			survey_year = 2015L,
			hhid = as.character(r4b$hhid),
			parcel = r4b$parcelID,
			plot = r4b$plotID,
			code = r4b$cropID,
			other = tolower(trimws(r4b$cropID_other)),
			acres = r4b$a4bq7,
			stand = r4b$a4bq8,
			percent = r4b$a4bq9,
			seed_qty = r4b$abaq11a,
			seed_unit = r4b$a4bq11b,
			seed_type = r4b$a4bq13,
			plant_month = r4b$a4bq9_1,
			plant_year = r4b$a4bq9_2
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
			"sukuma", "bugga", "eucalptus trees", "eucalyptus", "garlic", "ntula", "bull rash", "bullrush",
			"cucumber", "egg plants", "okra", "ovacado", "pop corns", "red pepper", "spinach"
		),
		crop = c(
			"kale", "amaranth", "eucalyptus", "eucalyptus", "garlic", "african eggplant", "pearl millet", "pearl millet",
			"cucumber", "eggplant", "okra", "avocado", "popcorn", "chili pepper", "spinach"
		),
		part = c(
			"leaves", "leaves", "wood", "wood", "bulbs", "fruit", "grain", "grain", "fruit", "fruit", "fruit", "fruit",
			"grain", "fruit", "leaves"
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
	# 2 is 2001, 3 is 2002, etc. 1 is 2000 or before
	year <- ifelse(d$plant_year > 1, d$plant_year + 1999, NA)
	d$planting_date <- ifelse(is.na(year) | !(d$plant_month %in% 1:12), NA, paste0(year, "-", formatC(d$plant_month, width = 2, flag = "0")))
	# too long ago for an annual crop
	d$planting_date[which(annual & year < d$survey_year - 1)] <- NA
	# kg, g, sacks, tins and baskets of a stated weight
	d$seed_kg <- d$seed_qty * c(1, 0.001, 120, 100, 80, 50, 2, 1, 0.5, 20, 10, 5, 2)[match(d$seed_unit, c(1, 2, 9:12, 29:31, 37:40))]
	d$seed_kg[!annual] <- NA

### harvest
	d5 <- rbind(
		data.frame(
			season = "second",
			hhid = as.character(r5a$hhid),
			parcel = r5a$parcelID,
			plot = r5a$plotID,
			code = r5a$cropID,
			immature = r5a$a5aq5_2,
			qty = r5a$a5aq6a,
			state = r5a$a5aq6b,
			unit = r5a$a5aq6c,
			factor = r5a$a5aq6d,
			month = r5a$a5aq6f,
			year = r5a$a5aq6f_1,
			sold = r5a$a5aq7a,
			sold_unit = r5a$a5aq7c,
			value = r5a$a5aq8
		),
		data.frame(
			season = "first",
			hhid = as.character(r5b$hhid),
			parcel = r5b$parcelID,
			plot = r5b$plotID,
			code = r5b$cropID,
			immature = r5b$a5bq5_2,
			qty = r5b$a5bq6a,
			state = r5b$a5bq6b,
			unit = r5b$a5bq6c,
			factor = r5b$a5bq6d,
			month = r5b$a5bq6f,
			year = r5b$a5bq6f_1,
			sold = r5b$a5bq7a,
			sold_unit = r5b$a5bq7c,
			value = r5b$a5bq8
		)
	)
	# months 13 to 24 are in 2015 and months 25 to 27 in 2016. The value of the sales is in 100 UGX
	i <- which(d5$month > 12)
	d5$year[i] <- 2014 + (d5$month[i] - 1) %/% 12
	d5$month[i] <- (d5$month[i] - 1) %% 12 + 1
	d5$value <- d5$value * 100
	ok <- d5$month %in% 1:12 & d5$year %in% 2014:2016
	d5$harvest_date <- ifelse(ok, paste0(d5$year, "-", formatC(d5$month, width = 2, flag = "0")), NA)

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
		hhid = as.character(rh$hhid),
		district = toupper(trimws(rh$district_name)),
		parish = carobiner::fix_name(rh$parish_name, "title"),
		urban = rh$urban
	)
	# newer districts and the GADM (4.1) district that they were part of
	new_district <- data.frame(
		district = c(
			"ABIM", "AGAGO", "ALEBTONG", "AMOLATAR", "AMURIA", "AMURU", "BUDUDA", "BUHWEJU",
			"BUIKWE", "BUKEDEA", "BUKOMANSIMBI", "BULAMBULI", "BUTALEJA", "BUTAMBALA", "BUYENDE", "DOKOLO",
			"IBANDA", "ISINGIRO", "KAABONG", "KALIRO", "KALUNGU", "KIBAALE", "KIBUKU", "KIRUHURA",
			"KIRYANDONGO", "KOBOKO", "KOLE", "KWEEN", "KYANKWANZI", "KYEGEGWA", "LAMWO", "LUUKA",
			"LWENGO", "LYANTONDE", "MANAFWA", "MARACHA", "MITOOMA", "MITYANA", "NAKASEKE", "NAMAYINGO",
			"NAMUTUMBA", "NAPAK", "NGORA", "NTOROKO", "NWOYA", "OTUKE", "OYAM", "SERERE",
			"SHEEMA", "SSEMBABULE", "ZOMBO"
		),
		adm1 = c(
			"Kotido", "Pader", "Lira", "Lira", "Katakwi", "Gulu", "Mbale", "Bushenyi",
			"Mukono", "Kumi", "Masaka", "Sironko", "Tororo", "Mpigi", "Kamuli", "Lira",
			"Mbarara", "Mbarara", "Kotido", "Kamuli", "Masaka", "Kibale", "Pallisa", "Mbarara",
			"Masindi", "Arua", "Apac", "Kapchorwa", "Kiboga", "Kyenjojo", "Kitgum", "Iganga",
			"Masaka", "Rakai", "Mbale", "Arua", "Bushenyi", "Mubende", "Luwero", "Bugiri",
			"Iganga", "Moroto", "Kumi", "Bundibugyo", "Gulu", "Lira", "Apac", "Soroti",
			"Bushenyi", "Sembabule", "Nebbi"
		)
	)
	i <- match(dh$district, new_district$district)
	dh$adm1 <- ifelse(is.na(i), carobiner::fix_name(dh$district, "title"), new_district$adm1[i])
	dh$location <- ifelse(is.na(dh$parish), carobiner::fix_name(dh$district, "title"), paste0(dh$parish, ", ", carobiner::fix_name(dh$district, "title")))
	dh$location[is.na(dh$district)] <- NA
	geo <- data.frame(
		hhid = as.character(rg$hhid),
		longitude = rg$pub_lon_mod,
		latitude = rg$pub_lat_mod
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
			"Apac", "Arua", "Bugiri", "Bushenyi", "Hoima", "Iganga", "Jinja", "Kabale",
			"Kabarole", "Kampala", "Kamuli", "Kasese", "Kayunga", "Kibale", "Kitgum", "Kotido",
			"Kumi", "Kyenjojo", "Lira", "Luwero", "Masaka", "Masindi", "Mayuge", "Mbale",
			"Mbarara", "Moyo", "Mubende", "Nebbi", "Ntungamo", "Sembabule", "Sironko", "Soroti",
			"Tororo"
		),
		longitude = c(
			32.6228, 31.1659, 33.7844, 30.1637, 31.241, 33.5252, 33.2248, 30.0157, 30.2649, 32.5898, 33.1315, 30.0078,
			32.8593, 31.0028, 32.917, 34.0795, 33.9674, 30.8669, 33.0926, 32.2423, 31.7909, 31.85, 33.5356, 34.3056,
			30.8026, 31.5877, 31.706, 31.1309, 30.3032, 31.4089, 34.2783, 33.5548, 34.0036
		),
		latitude = c(
			2.1181, 3.1451, 0.4371, -0.4236, 1.4339, 0.7685, 0.556, -1.2336, 0.6239, 0.3172, 1.071, 0.1386,
			0.9922, 0.9278, 3.5077, 3.3453, 1.4235, 0.5697, 2.0474, 1.0031, -0.3222, 1.8491, 0.3864, 0.9678,
			-0.4315, 3.4899, 0.5168, 2.4676, -0.9538, -0.0526, 1.3291, 1.6677, 0.8109
		),
		radius = c(
			79000, 69000, 77000, 57000, 73000, 41000, 24000, 41000, 50000, 12000, 57000, 50000,
			58000, 60000, 93000, 110000, 47000, 55000, 98000, 71000, 234000, 71000, 49000, 32000,
			82000, 47000, 85000, 47000, 39000, 53000, 36000, 65000, 37000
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

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

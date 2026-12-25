# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fertilizer_type: nitrate, phosphate, potash, mixed

carob_script <- function(path) {

"
Uganda - National Panel Survey 2019-2020

The UNPS aims at producing annual estimates in key policy areas; and providing a platform for experimenting with and assessing national policies and programs. Explicitly, the objectives of the UNPS include: 1. To provide information required for monitoring the National Development Strategy, of major programs such as National Agricultural Advisory Services (NAADS) and General Budget Support, and also to provide information for the compilation of the National Accounts (e.g. agricultural production); 2. To provide high quality nationally representative information on income dynamics at the household level as well as information on service delivery and consumption expenditure estimates annually; to monitor poverty and service outcomes in interim years of other national survey efforts, such as the Uganda National Household Survey (UNHS), Uganda Demographic and Health Survey (UDHS) and National Service Delivery Surveys (NSDS); 3. To provide a framework for low-cost experimentation with different policy interventions to e.g. reduce teacher absenteeism, improve ante-natal and post-natal care, and assess the effect of subsidies on agricultural inputs among others; 4. To provide a framework for policy oriented analysis and capacity building substantiated with the UGDR and support to other research which feed into the Annual Policy Implementation Review; and 5. To facilitate randomized impact evaluations of interventions whose effects cannot currently be readily assessed through the existing system of national household surveys.
"

	issues <- "
	Harvests of maize on the cob, beans in pods and other unthreshed grain and seed crops give no yield (3,298 harvests).
	These include 1,530 harvests of beans in pods and 1,454 of maize on the cob.
	Harvests of dried roots and tubers (550, mostly cassava) give no yield, because other harvests are fresh.
	The kg per unit is from the respondents and differs between households for the same unit.
	No yield if that weight can not be right (151 harvests), e.g. a 100 kg sack of 1 kg.
	Yields set to NA: 24 that are too high and 10 below 10 kg/ha (limits in the notes).
	The nutrient content of the fertilizers ('nitrate', 'mixed', etc.) is not known; N, P and K are NA if they were used.
	Beans are assumed to be common bean; the questionnaire does not name the species.
	There are no public coordinates for this round. Coordinates are the centroid of the (older, GADM 4.1) district.
	Soil type, soil quality and topography are not in the files.
	Later harvests of partly harvested crops (97 records, mostly cassava) were added to the first harvest. It is not clear if they include it.
	4 records have no coordinates and no usable district.
"

	notes <- "
	One record for each crop on each plot in each season (sections 4A and 4B).
	Section A is the second season of 2018 and section B the first season of 2019; survey_year is the year of the season.
	Yield of perennial crops (banana, coffee, cassava) is the harvest in that season, not in a year.
	Areas are in acres (1 acre is 0.4046863 ha). field_size is the plot; yield uses the share of the plot with the crop.
	Plot areas above 100 acres or more than twice the parcel were set to NA (3 records).
	Values per ha are NA if the crop area is below 0.005 ha (75 records).
	Harvests in kg and in local units with the reported weight of the unit were added for each crop, plot and season.
	Yield is NA if one of the harvests can not be used. Harvests of 0 kg are NA.
	Highest yields: 10,000 kg/ha for grain, seed, cotton and leaves (not cabbage), 30,000 for coffee cherries, 100,000 for others.
	Groundnut in the shell and paddy rice were kept, but not if harvested with the stalks (16 harvests).
	Coffee is dry beans (yield_part is seed) or cherries, fresh or dry (yield_part is fruit; 933 yields).
	variety is the type of banana (cooking, beer or sweet).
	Fertilizer and organic matter are reported for the plot and divided by the plot area.
	Fertilizer amounts above 1,000 kg/ha (5 records) were set to NA.
	seed_rate is only for grain and seed crops with seed in units of a stated weight; above 1,000 kg/ha is NA.
	crop_price is the value divided by the amount sold, if sold in kg or in the unit of the harvest.
	Pesticide use only has the main type; the other types are NA.
	Newer districts were matched to the GADM 4.1 district that they were part of. location is the parish and the reported district.
	All harvest columns (_1, _2, _11 and _21) were added; _2 is a second state of the same harvest.
	Fertilizer amounts in liters give NA.
	The names of 'other' crops are not in the public files; these records were removed.
	NOT PROCESSED: erosion, burning before planting, seed cost, crop losses after harvest, pesticide amounts, labor, use of the harvest, livestock and household sections.
"

	uri <- "doi:10.48529/nqzx-f196"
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
		carob_completion = 65,
		carob_effort = 0
	)

	r2a <- read.csv(ff[basename(ff) == "agsec2a.csv"], na.strings = c("", "NA"))
	r2b <- read.csv(ff[basename(ff) == "agsec2b.csv"], na.strings = c("", "NA"))
	r3a <- read.csv(ff[basename(ff) == "agsec3a.csv"], na.strings = c("", "NA"))
	r3b <- read.csv(ff[basename(ff) == "agsec3b.csv"], na.strings = c("", "NA"))
	r4a <- read.csv(ff[basename(ff) == "agsec4a.csv"], na.strings = c("", "NA"))
	r4b <- read.csv(ff[basename(ff) == "agsec4b.csv"], na.strings = c("", "NA"))
	r5a <- read.csv(ff[basename(ff) == "agsec5a.csv"], na.strings = c("", "NA"))
	r5b <- read.csv(ff[basename(ff) == "agsec5b.csv"], na.strings = c("", "NA"))
	rh <- read.csv(ff[grepl("HH/gsec1.csv$", ff)], na.strings = c("", "NA"))

### parcels
	d2 <- rbind(
		data.frame(
			hhid = as.character(r2a$hhid),
			parcel = r2a$parcelID,
			gps = r2a$s2aq4,
			farmer = r2a$s2aq5,
			tenure = r2a$s2aq7,
			soil = NA,
			quality = NA,
			water = r2a$a2aq18,
			topo = NA
		),
		data.frame(
			hhid = as.character(r2b$hhid),
			parcel = r2b$parcelID,
			gps = r2b$s2aq04,
			farmer = r2b$s2aq05,
			tenure = r2b$s2aq07,
			soil = NA,
			quality = NA,
			water = r2b$a2aq18,
			topo = NA
		)
	)
	d2 <- d2[!duplicated(d2[, c("hhid", "parcel")]), ]
	d2$parcel_acres <- pmax(d2$gps, d2$farmer, na.rm = TRUE)
	d2$land_tenure <- c("freehold", "leasehold", "mailo", "customary")[match(d2$tenure, 1:4)]
	d2$irrigated <- d2$water == 1
	d2 <- d2[, setdiff(names(d2), c("gps", "farmer", "tenure", "soil", "quality", "water", "topo"))]

### inputs on the plots
	d3 <- rbind(
		data.frame(
			season = "second",
			hhid = as.character(r3a$hhid),
			parcel = r3a$parcelID,
			plot = r3a$pltid,
			om = r3a$s3aq04,
			om_kg = ifelse(r3a$s3aq04a %in% 2, NA, r3a$s3aq05),
			om_source = r3a$s3aq12,
			fert = r3a$s3aq13,
			fert_type = r3a$s3aq14,
			fert_kg = ifelse(r3a$s3aq14a %in% 2, NA, r3a$s3aq15),
			pest = r3a$s3aq22,
			pest_type = r3a$s3aq23
		),
		data.frame(
			season = "first",
			hhid = as.character(r3b$hhid),
			parcel = r3b$parcelID,
			plot = r3b$pltid,
			om = r3b$s3bq04,
			om_kg = ifelse(r3b$s3bq04a %in% 2, NA, r3b$s3bq05),
			om_source = r3b$s3bq12,
			fert = r3b$s3bq13,
			fert_type = r3b$s3bq14,
			fert_kg = ifelse(r3b$s3bq13a %in% 2, NA, r3b$s3bq15),
			pest = r3b$s3bq22,
			pest_type = r3b$s3bq23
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
			survey_year = 2018L,
			hhid = as.character(r4a$hhid),
			parcel = r4a$parcelID,
			plot = r4a$pltid,
			code = r4a$cropID,
			acres = r4a$s4aq07,
			stand = r4a$s4aq08,
			percent = r4a$s4aq09,
			seed_qty = r4a$s4aq11a,
			seed_unit = r4a$s4aq11b,
			seed_type = r4a$s4aq13,
			plant_month = r4a$s4aq09_1,
			plant_year = r4a$s4aq09_2
		),
		data.frame(
			season = "first",
			survey_year = 2019L,
			hhid = as.character(r4b$hhid),
			parcel = r4b$parcelID,
			plot = r4b$pltid,
			code = r4b$cropID,
			acres = r4b$s4bq07,
			stand = r4b$s4bq08,
			percent = r4b$s4bq09,
			seed_qty = r4b$s4bq11a,
			seed_unit = r4b$s4bq11b,
			seed_type = r4b$s4bq13,
			plant_month = r4b$s4bq09_1,
			plant_year = r4b$s4bq09_2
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
	year <- ifelse(d$plant_year %in% 1960:2020, d$plant_year, NA)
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
			plot = r5a$pltid,
			code = r5a$cropID,
			immature = r5a$s5aq05_2,
			qty = r5a$s5aq06a_1,
			state = r5a$s5aq06c_1,
			unit = r5a$s5aq06b_1,
			factor = r5a$s5aq06d_1,
			month = r5a$s5aq06f_1,
			year = r5a$s5aq06f_1_1,
			sold = r5a$s5aq07a_1,
			sold_unit = r5a$s5aq07c_1,
			value = r5a$s5aq08_1,
			loss = r5a$s5aq22_1
		),
		data.frame(
			season = "second",
			hhid = as.character(r5a$hhid),
			parcel = r5a$parcelID,
			plot = r5a$pltid,
			code = r5a$cropID,
			immature = r5a$s5aq05_2,
			qty = r5a$s5aq06a_2,
			state = r5a$s5aq06c_2,
			unit = r5a$s5aq06b_2,
			factor = r5a$s5aq06d_2,
			month = r5a$s5aq06f_2,
			year = r5a$s5aq06f_1_2,
			sold = r5a$s5aq07a_2,
			sold_unit = r5a$s5aq07c_2,
			value = r5a$s5aq08_2,
			loss = NA
		),
		data.frame(
			season = "second",
			hhid = as.character(r5a$hhid),
			parcel = r5a$parcelID,
			plot = r5a$pltid,
			code = r5a$cropID,
			immature = r5a$s5aq05_2,
			qty = r5a$s5aq06a_11,
			state = r5a$s5aq06c_11,
			unit = r5a$s5aq06b_11,
			factor = r5a$s5aq06d_11,
			month = r5a$s5aq06f_11,
			year = r5a$s5aq06f_1_11,
			sold = r5a$s5aq07a_11,
			sold_unit = r5a$s5aq07c_11,
			value = r5a$s5aq08_11,
			loss = NA
		),
		data.frame(
			season = "second",
			hhid = as.character(r5a$hhid),
			parcel = r5a$parcelID,
			plot = r5a$pltid,
			code = r5a$cropID,
			immature = r5a$s5aq05_2,
			qty = r5a$s5aq06a_21,
			state = r5a$s5aq06c_21,
			unit = r5a$s5aq06b_21,
			factor = r5a$s5aq06d_21,
			month = r5a$s5aq06f_21,
			year = r5a$s5aq06f_1_21,
			sold = r5a$s5aq07a_21,
			sold_unit = r5a$s5aq07c_21,
			value = r5a$s5aq08_21,
			loss = NA
		),
		data.frame(
			season = "first",
			hhid = as.character(r5b$hhid),
			parcel = r5b$parcelID,
			plot = r5b$pltid,
			code = r5b$cropID,
			immature = r5b$s5bq05_2,
			qty = r5b$s5bq06a_1,
			state = r5b$s5bq06c_1,
			unit = r5b$s5bq06b_1,
			factor = r5b$s5bq06d_1,
			month = r5b$s5bq06f_1,
			year = r5b$s5bq06f_1_1,
			sold = r5b$s5bq07a_1,
			sold_unit = r5b$s5bq07c_1,
			value = r5b$s5bq08_1,
			loss = r5b$s5bq22_1
		),
		data.frame(
			season = "first",
			hhid = as.character(r5b$hhid),
			parcel = r5b$parcelID,
			plot = r5b$pltid,
			code = r5b$cropID,
			immature = r5b$s5bq05_2,
			qty = r5b$s5bq06a_2,
			state = r5b$s5bq06c_2,
			unit = r5b$s5bq06b_2,
			factor = r5b$s5bq06d_2,
			month = r5b$s5bq06f_2,
			year = r5b$s5bq06f_1_2,
			sold = r5b$s5bq07a_2,
			sold_unit = r5b$s5bq07c_2,
			value = r5b$s5bq08_2,
			loss = NA
		)
	)
	ok <- d5$month %in% 1:12 & d5$year %in% 2018:2020
	d5$harvest_date <- ifelse(ok, paste0(d5$year, "-", formatC(d5$month, width = 2, flag = "0")), NA)
	d5$season_constraint <- c("pests", "wild animals", "flood", "drought", "hail", "other")[match(d5$loss, c(1:5, 96))]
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
		hhid = as.character(rh$hhid),
		district = toupper(trimws(rh$district)),
		parish = carobiner::fix_name(rh$s1aq04a, "title"),
		urban = rh$urban
	)
	# newer districts and the GADM (4.1) district that they were part of
	new_district <- data.frame(
		district = c(
			"ABIM", "AGAGO", "ALEBTONG", "AMOLATAR", "AMUDAT", "AMURU", "BUDUDA", "BUGWERI",
			"BUHWEJU", "BUIKWE", "BUKEDEA", "BUKOMANSIMBI", "BULAMBULI", "BUNYANGABU", "BUTALEJA", "BUTAMBALA",
			"BUTEBO", "BUVUMA", "BUYENDE", "DOKOLO", "IBANDA", "ISINGIRO", "KAABONG", "KAGADI",
			"KAKUMIRO", "KALIRO", "KALUNGU", "KAPELEBYONG", "KASSANDA", "KIBAALE", "KIBUKU", "KIKUUBE",
			"KIRUHURA", "KIRYANDONGO", "KOBOKO", "KOLE", "KWANIA", "KWEEN", "KYANKWANZI", "KYEGEGWA",
			"KYOTERA", "LAMWO", "LUUKA", "LWENGO", "LYANTONDE", "MANAFWA", "MARACHA", "MITOOMA",
			"MITYANA", "NABILATUK", "NAKASEKE", "NAMAYINGO", "NAMISINDWA", "NAMTUMBA", "NAMUTUMBA", "NAPAK",
			"NGORA", "NTOROKO", "NWOYA", "OMORO", "OTUKE", "OYAM", "PAKWACH", "PALISA",
			"RUBANDA", "RUKIGA", "RUKINGIRI", "SERERE", "SHEEMA", "SSEMBABULE", "ZOMBO"
		),
		adm1 = c(
			"Kotido", "Pader", "Lira", "Lira", "Nakapiripirit", "Gulu", "Mbale", "Iganga",
			"Bushenyi", "Mukono", "Kumi", "Masaka", "Sironko", "Kabarole", "Tororo", "Mpigi",
			"Pallisa", "Mukono", "Kamuli", "Lira", "Mbarara", "Mbarara", "Kotido", "Kibale",
			"Kibale", "Kamuli", "Masaka", "Katakwi", "Mubende", "Kibale", "Pallisa", "Hoima",
			"Mbarara", "Masindi", "Arua", "Apac", "Apac", "Kapchorwa", "Kiboga", "Kyenjojo",
			"Rakai", "Kitgum", "Iganga", "Masaka", "Rakai", "Mbale", "Arua", "Bushenyi",
			"Mubende", "Nakapiripirit", "Luwero", "Bugiri", "Mbale", "Iganga", "Iganga", "Moroto",
			"Kumi", "Bundibugyo", "Gulu", "Gulu", "Lira", "Apac", "Nebbi", "Pallisa",
			"Kabale", "Kabale", "Rukungiri", "Soroti", "Bushenyi", "Sembabule", "Nebbi"
		)
	)
	i <- match(dh$district, new_district$district)
	dh$adm1 <- ifelse(is.na(i), carobiner::fix_name(dh$district, "title"), new_district$adm1[i])
	dh$location <- ifelse(is.na(dh$parish), carobiner::fix_name(dh$district, "title"), paste0(dh$parish, ", ", carobiner::fix_name(dh$district, "title")))
	dh$location[is.na(dh$district)] <- NA
	d <- merge(d, dh, by = "hhid", all.x = TRUE)
	d$longitude <- d$latitude <- d$geo_uncertainty <- NA
	d$geo_from_source <- FALSE
	# district centroids
	centroid <- data.frame(
		adm1 = c(
			"Adjumani", "Apac", "Arua", "Bugiri", "Bundibugyo", "Bushenyi", "Busia", "Gulu",
			"Hoima", "Iganga", "Jinja", "Kabale", "Kabarole", "Kalangala", "Kampala", "Kamuli",
			"Kamwenge", "Kanungu", "Kapchorwa", "Kasese", "Katakwi", "Kayunga", "Kibale", "Kiboga",
			"Kisoro", "Kitgum", "Kotido", "Kumi", "Kyenjojo", "Lira", "Luwero", "Masaka",
			"Masindi", "Mayuge", "Mbale", "Mbarara", "Moroto", "Moyo", "Mpigi", "Mubende",
			"Mukono", "Nakapiripirit", "Nebbi", "Ntungamo", "Pader", "Pallisa", "Rakai", "Rukungiri",
			"Sembabule", "Sironko", "Soroti", "Tororo", "Wakiso", "Yumbe"
		),
		longitude = c(
			31.7865, 32.6228, 31.1659, 33.7844, 30.1316, 30.1637, 34.0146, 32.0894, 31.241, 33.5252, 33.2248, 30.0157,
			30.2649, 32.5906, 32.5898, 33.1315, 30.4594, 29.7243, 34.5519, 30.0078, 33.7912, 32.8593, 31.0028, 31.7515,
			29.674, 32.917, 34.0795, 33.9674, 30.8669, 33.0926, 32.2423, 31.7909, 31.85, 33.5356, 34.3056, 30.8026,
			34.4312, 31.5877, 31.9068, 31.706, 32.9169, 34.638, 31.1309, 30.3032, 33.092, 33.8679, 31.2495, 29.8912,
			31.4089, 34.2783, 33.5548, 34.0036, 32.4784, 31.2846
		),
		latitude = c(
			3.2383, 2.1181, 3.1451, 0.4371, 0.8068, -0.4236, 0.4079, 2.9013, 1.4339, 0.7685, 0.556, -1.2336,
			0.6239, -0.326, 0.3172, 1.071, 0.1983, -0.7462, 1.3532, 0.1386, 2.0293, 0.9922, 0.9278, 0.9875,
			-1.2026, 3.5077, 3.3453, 1.4235, 0.5697, 2.0474, 1.0031, -0.3222, 1.8491, 0.3864, 0.9678, -0.4315,
			2.497, 3.4899, 0.1411, 0.5168, 0.4623, 1.909, 2.4676, -0.9538, 2.9193, 1.1428, -0.515, -0.7027,
			-0.0526, 1.3291, 1.6677, 0.8109, 0.2896, 3.4924
		),
		radius = c(
			52000, 79000, 69000, 77000, 59000, 57000, 24000, 111000, 73000, 41000, 24000, 41000,
			50000, 62000, 12000, 57000, 49000, 40000, 33000, 50000, 65000, 58000, 60000, 59000,
			24000, 93000, 110000, 47000, 55000, 98000, 71000, 234000, 71000, 49000, 32000, 82000,
			91000, 47000, 68000, 85000, 91000, 63000, 47000, 39000, 73000, 57000, 80000, 45000,
			53000, 36000, 65000, 37000, 44000, 40000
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
		"om_kg", "parcel_acres", "district", "parish", "urban", "seed_qty", "seed_unit", "seed_kg", "plant_month", "plant_year"
	))]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

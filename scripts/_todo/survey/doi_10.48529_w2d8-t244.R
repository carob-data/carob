# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fertilizer_type: nitrate, phosphate, potash, mixed

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Uganda - National Panel Survey 2010-2011

The Uganda National Panel Survey (UNPS) was carried out to collect high quality data on key outcome indicators such as poverty, service delivery, employment and to monitor government's development programs like the National Development Plan (NDP) on an annual basis. The 2010/11 survey collected information on socio-economic characteristics at household, individual and community levels.The UNPS 2010/11 was comprised of six modules: the Socio-Economic, Woman, Agriculture, Fisheries, Community and Market Price modules. The survey covered 3,200 households that were scientifically selected and followed for re-interview in 2009/10 and 2010/11. The objectives of the survey were: 1) To provide information required for monitoring the NDP and other development objectives like the JAF, MDGs as well as specific programs such as the National Agricultural Advisory Services (NAADS) among others. 2) To provide high quality nationally representative information on income dynamics at the household level as well as annual consumption expenditure estimates to monitor poverty in years between Uganda National Household Surveys (UNHS). 3) To supply regular data on agriculture in order to characterize and monitor the performance of the agricultural sector.
"

	issues <- "
	Harvests of maize on the cob, beans in pods and other unthreshed grain and seed crops give no yield (3,095 harvests).
	These include 1,415 harvests of beans in pods and 1,349 of maize on the cob.
	Harvests of dried roots and tubers (422, mostly cassava) give no yield, because other harvests are fresh.
	The kg per unit is from the respondents and differs between households for the same unit.
	No yield if that weight can not be right (128 harvests), e.g. a 100 kg sack of 1 kg.
	Yields set to NA: 156 that are too high and 30 below 10 kg/ha (limits in the notes).
	The nutrient content of the fertilizers ('nitrate', 'mixed', etc.) is not known; N, P and K are NA if they were used.
	Beans are assumed to be common bean; the questionnaire does not name the species.
	Crop codes 891 and 991 are not in the codebook; their 77 records were removed.
	The year of harvest is not reported. It was assumed to be 2010, or 2011 for January to June in the second season.
	Planting dates and seed amounts were not asked in this round.
	variety_type is only known for purchased seed.
	14 records have no coordinates and no usable district.
"

	notes <- "
	One record for each crop on each plot in each season (sections 4A and 4B).
	Section A is the first season of 2010 and section B the second season of 2010; survey_year is the year of the season.
	Yield of perennial crops (banana, coffee, cassava) is the harvest in that season, not in a year.
	Areas are in acres (1 acre is 0.4046863 ha). field_size is the plot; yield uses the share of the plot with the crop.
	Plot areas above 100 acres or more than twice the parcel were set to NA (224 records).
	Values per ha are NA if the crop area is below 0.005 ha (129 records).
	Harvests in kg and in local units with the reported weight of the unit were added for each crop, plot and season.
	Yield is NA if one of the harvests can not be used. Harvests of 0 kg are NA.
	Highest yields: 10,000 kg/ha for grain, seed, cotton and leaves (not cabbage), 30,000 for coffee cherries, 100,000 for others.
	Groundnut in the shell and paddy rice were kept.
	Coffee is dry beans (yield_part is seed) or cherries, fresh or dry (yield_part is fruit; 716 yields).
	variety is the type of banana (cooking, beer or sweet).
	Fertilizer and organic matter are reported for the plot and divided by the plot area.
	crop_price is the value divided by the amount sold, if sold in kg or in the unit of the harvest.
	Pesticide use only has the main type; the other types are NA.
	Newer districts were matched to the GADM 4.1 district that they were part of. location is the parish and the reported district.
	Coordinates are displaced by the data providers. District centroids are used if they are missing (113 records).
	Fallow, pasture, bush, trees and 'other' crops without a name were removed.
	Households 3153001602 and 3153001603 have the same records in the first season; the second one was removed.
	NOT PROCESSED: erosion, main source of the organic fertilizer, seed cost, burning before planting, pesticide amounts, labor, use of the harvest, livestock and household sections.
"

	uri <- "doi:10.48529/w2d8-t244"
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
		carob_effort = 0,
		data_citation = "Uganda Bureau of Statistics. Uganda - National Panel Survey 2010-2011. World Bank. https://doi.org/10.48529/w2d8-t244"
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
	rg <- read.csv(ff[basename(ff) == "UNPS_Geovars_1011.csv"], na.strings = c("", "NA"))

### parcels
	d2 <- rbind(
		data.frame(
			hhid = as.character(r2a$HHID),
			parcel = r2a$prcid,
			gps = r2a$a2aq4,
			farmer = r2a$a2aq5,
			tenure = r2a$a2aq7,
			soil = r2a$a2aq18,
			quality = r2a$a2aq19,
			water = r2a$a2aq20,
			topo = r2a$a2aq21
		),
		data.frame(
			hhid = as.character(r2b$HHID),
			parcel = r2b$prcid,
			gps = r2b$a2bq4,
			farmer = r2b$a2bq5,
			tenure = r2b$a2bq7,
			soil = r2b$a2bq17,
			quality = r2b$a2bq18,
			water = r2b$a2bq19,
			topo = r2b$a2bq20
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
			parcel = r3a$prcid,
			plot = r3a$pltid,
			om = r3a$a3aq4,
			om_kg = r3a$a3aq5,
			om_source = NA,
			fert = r3a$a3aq14,
			fert_type = r3a$a3aq15,
			fert_kg = r3a$a3aq16,
			pest = r3a$a3aq26,
			pest_type = r3a$a3aq27
		),
		data.frame(
			season = "second",
			hhid = as.character(r3b$HHID),
			parcel = r3b$prcid,
			plot = r3b$pltid,
			om = r3b$a3bq4,
			om_kg = r3b$a3bq5,
			om_source = NA,
			fert = r3b$a3bq14,
			fert_type = r3b$a3bq15,
			fert_kg = r3b$a3bq16,
			pest = r3b$a3bq26,
			pest_type = r3b$a3bq27
		)
	)
	d3 <- d3[!duplicated(d3[, c("season", "hhid", "parcel", "plot")]), ]
	d3$OM_used <- d3$om == 1
	d3$OM_type <- "unknown"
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
			survey_year = 2010L,
			hhid = as.character(r4a$HHID),
			parcel = r4a$prcid,
			plot = r4a$pltid,
			code = r4a$cropID,
			acres = r4a$a4aq8,
			stand = r4a$a4aq7,
			percent = r4a$a4aq9,
			seed_type = r4a$a4aq13
		),
		data.frame(
			season = "second",
			survey_year = 2010L,
			hhid = as.character(r4b$HHID),
			parcel = r4b$prcid,
			plot = r4b$pltid,
			code = r4b$cropID,
			acres = r4b$a4bq8,
			stand = r4b$a4bq7,
			percent = r4b$a4bq9,
			seed_type = r4b$a4bq13
		)
	)
	# all records of household 3153001603 are the same as those of household 3153001602
	d <- d[d$hhid != "3153001603", ]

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

### harvest
	d5 <- rbind(
		data.frame(
			season = "first",
			hhid = as.character(r5a$HHID),
			parcel = r5a$prcid,
			plot = r5a$pltid,
			code = r5a$cropID,
			qty = r5a$a5aq6a,
			state = r5a$a5aq6b,
			unit = r5a$a5aq6c,
			factor = r5a$a5aq6d,
			month = r5a$a5aq6f,
			year = NA,
			sold = r5a$a5aq7a,
			sold_unit = r5a$a5aq7c,
			value = r5a$a5aq8
		),
		data.frame(
			season = "second",
			hhid = as.character(r5b$HHID),
			parcel = r5b$prcid,
			plot = r5b$pltid,
			code = r5b$cropID,
			qty = r5b$a5bq6a,
			state = r5b$a5bq6b,
			unit = r5b$a5bq6c,
			factor = r5b$a5bq6d,
			month = r5b$a5bq6f,
			year = NA,
			sold = r5b$a5bq7a,
			sold_unit = r5b$a5bq7c,
			value = r5b$a5bq8
		)
	)
	# the year of the harvest is not reported
	d5$year <- ifelse(d5$season == "first", 2010, ifelse(d5$month > 6, 2010, 2011))
	d5$month[which(d5$season == "first" & d5$month < 4)] <- NA
	ok <- d5$month %in% 1:12 & d5$year %in% 2010:2011
	d5$harvest_date <- ifelse(ok, paste0(d5$year, "-", formatC(d5$month, width = 2, flag = "0")), NA)

	d5 <- d5[which(d5$qty > 0), ]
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
	d$fertilizer_amount <- d$fert_kg / field_ha
	d$fertilizer_amount[which(d$fertilizer_amount > 1000)] <- NA
	# the composition of the fertilizers is not known
	d$N_fertilizer <- ifelse(d$fertilizer_used, NA, 0)
	d$P_fertilizer <- d$K_fertilizer <- d$N_fertilizer
	d$OM_amount <- d$om_kg / field_ha
	d$OM_amount[which(d$OM_amount > 100000)] <- NA

### location
	dh <- data.frame(
		hhid = as.character(rh$HHID),
		district = toupper(trimws(rh$h1aq1)),
		parish = carobiner::fix_name(rh$h1aq4b, "title"),
		urban = rh$urban
	)
	# newer districts and the GADM (4.1) district that they were part of
	new_district <- data.frame(
		district = c(
			"ALEBTONG", "AMOLATAR", "AMUDAT", "AMURIA", "AMURU", "BUDAKA", "BUDUDA", "BUHWEJU",
			"BUIKWE", "BUKEDEA", "BUKOMANSIMBI", "BUKWO", "BULAMBULI", "BULIISA", "BUTALEJA", "BUVUMA",
			"BUYENDE", "DOKOLO", "GOMBA", "IBANDA", "ISINGIRO", "KAABONG", "KALIRO", "KALUNGU",
			"KIBAALE", "KIBUKU", "KIRUHURA", "KIRYANDONGO", "KOBOKO", "KOLE", "KYANKWANZI", "KYEGEGWA",
			"LAMWO", "LUUKA", "LUWEERO", "LWENGO", "LYANTONDE", "MANAFWA", "MARACHA", "MITOOMA",
			"MITYANA", "MIYANA", "NAKASEKE", "NAMAYINGO", "NAMUTUMBA", "NAPAK", "NGORA", "NTOROKO",
			"OTUKE", "OYAM", "RUBIRIZI", "SERERE", "SHEEMA", "SSEMBABULE", "ZOMBO"
		),
		adm1 = c(
			"Lira", "Lira", "Nakapiripirit", "Katakwi", "Gulu", "Pallisa", "Mbale", "Bushenyi",
			"Mukono", "Kumi", "Masaka", "Kapchorwa", "Sironko", "Masindi", "Tororo", "Mukono",
			"Kamuli", "Lira", "Mpigi", "Mbarara", "Mbarara", "Kotido", "Kamuli", "Masaka",
			"Kibale", "Pallisa", "Mbarara", "Masindi", "Arua", "Apac", "Kiboga", "Kyenjojo",
			"Kitgum", "Iganga", "Luwero", "Masaka", "Rakai", "Mbale", "Arua", "Bushenyi",
			"Mubende", "Mubende", "Luwero", "Bugiri", "Iganga", "Moroto", "Kumi", "Bundibugyo",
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
			"Apac", "Arua", "Bundibugyo", "Bushenyi", "Kabale", "Luwero", "Nebbi", "Wakiso"
		),
		longitude = c(
			32.6228, 31.1659, 30.1316, 30.1637, 30.0157, 32.2423, 31.1309, 32.4784
		),
		latitude = c(
			2.1181, 3.1451, 0.8068, -0.4236, -1.2336, 1.0031, 2.4676, 0.2896
		),
		radius = c(
			79000, 69000, 59000, 57000, 41000, 71000, 47000, 44000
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
		"om_kg", "parcel_acres", "district", "parish", "urban"
	))]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha): the field size times the share of the field reserved for the crop
# survey_group: treatment arm that the village was assigned to (the project had not started at the time of the survey)

## NEW VALUES
# season: A (September to January), B (February to June), C (July to September); the seasons of Rwanda
# crop: tree tomato (Solanum betaceum)

carob_script <- function(path) {

"
Dataset for: Replication data for: Impact Evaluation of the Scaling Up Sweetpotato Through Agriculture and Nutrition (SUSTAIN) Project in Rwanda: Baseline Household Survey and Listing Data, 2014-2015

Vitamin A deficiency (VAD) is a widespread health problem among young children and pregnant women in many countries in Africa. One effective and low cost solution to fight VAD is to introduce a biofortified staple food crop that is rich in vitamin A, such as the beta-carotene-rich orange fleshed Sweetpotato (OFSP). Scaling Up Sweetpotato Through Agriculture and Nutrition (SUSTAIN) is a project led by the International Potato Center (CIP) with support from the U.K. Department for International Development to deliver the benefits of OFSP to millions of farming households and thousands of urban and rural consumers in Kenya, Malawi, Mozambique, and Rwanda by taking an integrated agriculture-nutrition-marketing approach. As an independent evaluation partner, Michigan State University had designed a randomized-controlled trial (RCT) field experiment to test the effectiveness of different combinations of the integrated agriculture-nutrition-market approach of promoting the adoption and consumption of OFSP at scale. The research design consisted of randomly assigning project villages to one of the following six treatment arms: 1) Base model: All the components of the integrated Agriculture, Nutrition and Marketing approach; 2) Base model less nutrition counseling; 2) Base model less marketing; 4) Base model less nutrition counseling and marketing; 5) Base model, but only one season; and 6) Base model with the second time vine distribution at a higher price. The evaluation was designed to address the following research questions: 1) Which combinations of market promotion and nutrition information dissemination are most cost effective for promoting production and consumption of OFSP by a large number of beneficiaries (scale) to meet their nutritional needs (intensity) over time (sustainability)? 2) Which factors are important in determining OFSP adoption by farmers, and their consumption among children and women? Do the different promotion strategies influence them differently? 3) How do the effects of various project components involving training and knowledge dissemination (e.g., nutritional information, market information) differ across different recipient and household characteristics (e.g., gender, age, education of recipient of training and of household head)? This dataset is an output of household surveys of potential project beneficiaries conducted in 8 districts in Rwanda in 2014-2015 by Michigan State University to serve as a baseline for the impact evaluation.
"

issues <- "
	yield of grains and pulses is the 'dry/final' harvest. Many households also report a 'green/fresh' harvest, which is not included.
	Field sizes are farmer estimates, mostly in steps, and the known areas in 'hectares' are often not credible (median 1 ha).
	yield is low for most crops; bean medians are below those of the Super Foods surveys (doi:10.21223/P3/72YL8Q and IPJKPG).
	The survey was in December 2014 to April 2015, but asked for September 2013 to September 2014.
"

notes <- "
	One record per household x season x field x crop, from the land allocation of seasons A (Sep 2013 - Jan 2014), B (Feb - June 2014) and C (July - Sep 2014).
	Season B: harvest by field and crop. It was recorded for one third of the planted fields only.
	Seasons A and C: harvest by household and crop, divided by the area of all fields with that crop; fields of a household have the same yield (569 yields are such repeats).
	Harvests of crops that are not in the land allocation of that field or season have no area, and were left out (about 1300 of 6600).
	A step is 1 m ('intambwe'), as in the questionnaire of doi:10.21223/P3/72YL8Q.
	yield is only computed for kg, tonnes, and igitebo (20 kg, only sweetpotato; same source). Sacks, baskets, basins, cups and pieces have no sourced weight.
	Per-hectare values are NA for areas below 0.005 ha (50 m2). Areas above 10 ha are NA (wrong unit). Yields that are not possible are NA.
	Fertilizer amounts are for all products together; N and P are only given for fields with one known product.
	seed_rate is only given for pure stands. labour is for all work on the field in season B, by family and hired workers.
	Costs, crop_amount_sold and crop_price of seasons A and C are for the household and crop, and repeated for each field.
	Woodlots, fallow and crops without an identified name were left out.
	The GPS positions, and cell and village names were removed by the authors; coordinates are for the district.
	NOT PROCESSED: harvest months of sweetpotato by household (g201-g220), vine quantities, cost of machinery, soil and land quality.
	NOT PROCESSED: labour of seasons A and C (days of hired labour are partly money), household expenses, remittances, assets, consumption, nutrition.
	NOT PROCESSED: SUSTAIN_Baseline_LISTING_Data2015_v11.dta (listing of all households in the villages, no yields).
"

	uri <- "doi:10.21223/P3/MKWO5O"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP; MSU",
		publication = NA,
		project = "SUSTAIN",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60
	)

	f1 <- ff[basename(ff) == "SUSTAIN_Baseline_HHSurvey2015_HH_level_v11.dta"]
	f2 <- ff[basename(ff) == "SUSTAIN_Baseline_HHSurvey2015_INDIVIDUAL_Level_v11.dta"]
	f3 <- ff[basename(ff) == "SUSTAIN_Baseline_HHSurvey2015_PLOT_level_v11.dta"]
	f4 <- ff[basename(ff) == "SUSTAIN_Baseline_HHSurvey2015_CROP_level_v11.dta"]

	r1 <- haven::read_dta(f1, col_select=c("hhid", "pcode", "dcode", "scode", "tr_group", "surveydate", "a18", "e59",
		"e47e47_number", "e48e48_number", "e49e49_number", "e50e50_number", "e51e51_number", "e53e53_number"))
	r2 <- haven::zap_labels(haven::read_dta(f2, col_select=c("hhid", "b105", "b106", "b112")))
	r3 <- haven::zap_labels(haven::read_dta(f3))
	r4 <- haven::zap_labels(haven::read_dta(f4))

### codes
	crops <- c("1"="maize", "2"="rice", "3"="sorghum", "4"="cassava", "5"="sweetpotato", "6"="common bean",
		"7"="groundnut", "8"="banana", "10"="potato", "11"="coffee", "12"="tomato", "13"="chili pepper",
		"14"="pineapple", "15"="sunflower", "16"="sesame", "17"="sugarcane", "23"="papaya", "26"="mango",
		"50"="pea", "62"="soybean", "86"="passion fruit", "87"="taro", "88"="napier grass")
	# Kinyarwanda names of other crops
	other <- c(intoryi="african eggplant", intaryi="african eggplant", intiryi="african eggplant",
		amashu="cabbage", choux="cabbage", "imboga (amashu)"="cabbage",
		ingano="wheat", dodo="amaranth", idodo="amaranth", "imboga za dodo"="amaranth",
		imboga="vegetable", inboga="vegetable", "imboga zose"="vegetable", urutoki="banana",
		karoti="carrot", karote="carrot", kaloti="carrot", carotte="carrot", carrotti="carrot",
		inyanya="tomato", ".inyanya"="tomato", inyaya="tomato", avoka="avocado", ibinyomoro="tree tomato", ibinyomora="tree tomato",
		puwavuro="bell pepper", powavuro="bell pepper", pavuro="bell pepper", pavro="bell pepper", pavron="bell pepper", poivron="bell pepper",
		ubunyobwa="groundnut", ibiyote="groundnut", uruyuzi="pumpkin", ibihaza="pumpkin", amacunga="orange", amateke="taro",
		urubingo="napier grass", amasaka="sorghum", beterave="beetroot", betarave="beetroot", ibikoro="yam",
		ibisheke="sugarcane", ibishekr="sugarcane", ibitunguru="onion", igitunguru="onion", ibitunguro="onion",
		kologete="zucchini", korigete="zucchini", ibihwagari="sunflower", imiteja="green bean", poivreau="leek",
		soya="soybean", uburo="finger millet", ibirayi="potato", inanasi="pineapple")
	grains <- c("maize", "rice", "sorghum", "wheat", "finger millet", "common bean", "pea", "soybean", "groundnut", "sunflower", "sesame", "coffee")
	pulses <- c("common bean", "pea", "soybean", "groundnut", "sesame", "sunflower")
	# kg per unit; igitebo (27) is only used for sweetpotato
	kg <- c("1"=1, "2"=0.001, "3"=1000)
	kg_sp <- c(kg, "27"=20)

### household
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = c("2"="Amajyepfo", "4"="Amajyaruguru", "5"="Iburasirazuba")[as.character(r1$pcode)],
		adm2 = as.character(haven::as_factor(r1$dcode)),
		adm3 = as.character(haven::as_factor(r1$scode)),
		interview_date = as.character(r1$surveydate),
		sex = c("male", "female")[r1$a18],
		survey_group = gsub("nutriion", "nutrition", as.character(haven::as_factor(r1$tr_group))),
		# borrowed money in the last 12 months
		credit_access = r1$e59 == 1
	)
	# cattle, goats and sheep, pigs. More than 100 animals are typing errors
	animals <- as.data.frame(r1[c("e47e47_number", "e48e48_number", "e49e49_number", "e50e50_number", "e51e51_number", "e53e53_number")])
	animals[animals > 100] <- NA
	d1$TLU <- as.vector(as.matrix(animals) %*% c(0.7, 0.7, 0.7, 0.1, 0.1, 0.2))

	d2 <- data.frame(
		hhid = as.character(r2$hhid),
		head = r2$b105 == 1,
		age = ifelse(r2$b106 >= 12, r2$b106, NA),
		# 0 to 6 is primary 0 to 6 and 7 to 12 is secondary 1 to 6; above that there are only levels
		education_years = ifelse(r2$b112 <= 12, r2$b112, NA)
	)
	d2a <- as.data.frame(table(hhid=d2$hhid), responseName="hh_size", stringsAsFactors=FALSE)
	dhh <- merge(d1, d2[d2$head, c("hhid", "age", "education_years")], by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d2a, by="hhid", all.x=TRUE)

### fields. Fields with several crops have several rows; the field variables are in all or in the first of these
	fld <- r3[!is.na(r3$d101), ]
	fld <- fld[!duplicated(fld[c("hhid", "d01")]), ]
	# ha, acre, m2, square step, are; a step is 1 m
	ha <- c(1, 0.4046863, 0.0001, 0.0001, 0.01)
	area <- ifelse(is.na(fld$d107), fld$d107length * fld$d107width / 10000, fld$d106 * ha[fld$d107])
	area[area <= 0 | area > 10] <- NA

	d3 <- data.frame(
		hhid = as.character(fld$hhid),
		field_id = fld$d01,
		field_size = area,
		landscape_position = c("upland", "lowland", "near house")[fld$d103],
		land_tenure = c("owned", "rented or borrowed", "government", "rented out")[fld$d101],
		irrigated = fld$d115 == 1
	)

	# inputs in season B
	fert <- fld$d301 == 1
	type <- c("NPK", "DAP", "urea", NA, "unknown")
	type1 <- type[fld$d302]
	type2 <- ifelse(fld$d303 == 88, NA, type[fld$d303])
	type3 <- ifelse(fld$d304 == 88, NA, type[fld$d304])
	one <- is.na(type2) & is.na(type3)
	days <- as.matrix(fld[paste0("d", 315:326)])
	# more than a year of work in one season is probably a payment
	days[days > 365] <- NA
	seed <- fld$d312a + fld$d312b
	d3b <- data.frame(
		hhid = as.character(fld$hhid),
		field_id = fld$d01,
		season = "B",
		fertilizer_used = fert,
		fertilizer_type = ifelse(fert, apply(cbind(type1, type2, type3), 1, \(i) paste(sort(unique(i)), collapse=";")), "none"),
		fertilizer_amount = ifelse(fert, ifelse(fld$d305 > 0, fld$d305 / area, NA), 0),
		N_fertilizer = ifelse(!fert, 0, ifelse(one, fld$d305 * c(NA, 0.18, 0.46, NA, NA)[fld$d302] / area, NA)),
		P_fertilizer = ifelse(!fert, 0, ifelse(one, fld$d305 * c(NA, 0.46 / 2.29, 0, NA, NA)[fld$d302] / area, NA)),
		K_fertilizer = ifelse(!fert, 0, ifelse(fld$d302 %in% 2:3 & (is.na(type2) | type2 %in% c("DAP", "urea")) & (is.na(type3) | type3 %in% c("DAP", "urea")), 0, NA)),
		fertilizer_cost = ifelse(fert, fld$d306 / area, 0),
		pesticide_used = fld$d307 == 1,
		pesticide_cost = ifelse(fld$d307 == 1, fld$d308 / area, 0),
		OM_used = fld$d309 == 1,
		OM_type = ifelse(fld$d309 == 1, "farmyard manure", "none"),
		OM_amount = ifelse(fld$d309 == 1, (fld$d310a + fld$d310b) / area, 0),
		OM_cost = ifelse(fld$d309 == 1, fld$d311 / area, 0),
		seed_rate = ifelse(fld$d212 == 1 & seed > 0, seed / area, NA),
		seed_cost = fld$d313 / area,
		labour = rowSums(days) / area
	)

### crops by field and season
	# variables with: cropping system, crop in pure stand, and crop and percentage of the area for up to 3 intercrops
	vars <- list(
		C = c("d203", "d204a", "d204", "d205", "d206", "d207", "d208", "d209"),
		B = c("d212", "d213a", "d213", "d214", "d215", "d216", "d217", "d218"),
		A = c("d221", "d222a", "d222", "d223", "d224", "d225", "d226", "d227")
	)
	d4 <- list()
	for (season in names(vars)) {
		v <- vars[[season]]
		for (i in c(2, 3, 5, 7)) {
			spec <- tolower(trimws(as.character(fld[[paste0(v[i], "_specify")]])))
			x <- data.frame(
				hhid = as.character(fld$hhid),
				field_id = fld$d01,
				season = season,
				crop = ifelse(fld[[v[i]]] == 99, other[spec], crops[as.character(fld[[v[i]]])]),
				pct = if (i == 2) 100 else fld[[v[i+1]]],
				intercropped = i > 2
			)
			# 1 is pure stand, 2 is intercropped
			d4[[paste(season, i)]] <- x[which(fld[[v[1]]] == ifelse(i == 2, 1, 2)), ]
		}
	}
	d4 <- do.call(rbind, d4)
	d4 <- d4[!is.na(d4$crop), ]
	# some crops were listed twice for a field
	d4 <- aggregate(pct ~ hhid + field_id + season + crop + intercropped, d4, sum)
	d4$pct[d4$pct <= 0 | d4$pct > 100] <- NA

	ic <- aggregate(crop ~ hhid + field_id + season, d4, \(i) paste(sort(unique(i)), collapse=";"))
	names(ic)[4] <- "all_crops"
	d4 <- merge(d4, ic, by=c("hhid", "field_id", "season"))
	d4$intercrops <- mapply(\(a, b) paste(setdiff(strsplit(a, ";")[[1]], b), collapse=";"), d4$all_crops, d4$crop)
	d4$intercrops <- ifelse(!d4$intercropped, "none", ifelse(d4$intercrops == "", NA, d4$intercrops))
	d4$all_crops <- NULL

	d <- merge(d4, d3, by=c("hhid", "field_id"))
	d$crop_area <- d$field_size * d$pct / 100
	d$pct <- NULL
	d <- merge(d, d3b, by=c("hhid", "field_id", "season"), all.x=TRUE)

### harvest in season B, by field and crop
	h <- r3[!is.na(r3$d401), ]
	crop <- unname(ifelse(h$d401 == 99, other[tolower(trimws(h$d401_specify))], crops[as.character(h$d401)]))
	dry <- crop %in% grains
	fresh_kg <- ifelse(crop %in% "sweetpotato", kg_sp[as.character(h$d405)], kg[as.character(h$d405)])
	dry_kg <- kg[as.character(h$d410)]
	d5 <- data.frame(
		hhid = as.character(h$hhid),
		field_id = h$d01,
		season = "B",
		crop = crop,
		harvest = ifelse(dry, h$d407 * dry_kg, h$d402 * fresh_kg),
		crop_amount_sold = ifelse(dry, h$d409 * dry_kg, h$d404 * fresh_kg),
		value = ifelse(dry, h$d411, h$d406)
	)

### harvest and costs in seasons A and C, by household and crop
	crop <- unname(ifelse(r4$d500a == 99, other[tolower(trimws(r4$d500aname))], crops[as.character(r4$d500a)]))
	dry <- crop %in% grains
	sp <- crop %in% "sweetpotato"
	d6a <- data.frame(
		hhid = as.character(r4$hhid),
		season = "A",
		crop = crop,
		harvest = ifelse(dry, r4$d509 * kg[as.character(r4$d506)], r4$d501 * ifelse(sp, kg_sp[as.character(r4$d503)], kg[as.character(r4$d503)])),
		crop_amount_sold = ifelse(dry, r4$d512 * kg[as.character(r4$d506)], r4$d504 * ifelse(sp, kg_sp[as.character(r4$d503)], kg[as.character(r4$d503)])),
		value = ifelse(dry, r4$d515, r4$d507),
		fertilizer_cost = r4$d517,
		pesticide_cost = r4$d519,
		OM_cost = r4$d521,
		seed_cost = r4$d522a
	)
	d6c <- data.frame(
		hhid = as.character(r4$hhid),
		season = "C",
		crop = crop,
		harvest = ifelse(dry, r4$d510 * kg[as.character(r4$d514)], r4$d502 * ifelse(sp, kg_sp[as.character(r4$d511)], kg[as.character(r4$d511)])),
		crop_amount_sold = ifelse(dry, r4$d513 * kg[as.character(r4$d514)], r4$d505 * ifelse(sp, kg_sp[as.character(r4$d511)], kg[as.character(r4$d511)])),
		value = ifelse(dry, r4$d516, r4$d508),
		fertilizer_cost = r4$d518,
		pesticide_cost = r4$d520,
		OM_cost = r4$d522,
		seed_cost = r4$d523
	)
	d6 <- rbind(d6a[!is.na(r4$d501), ], d6c[!is.na(r4$d502), ])
	d6 <- d6[!is.na(d6$crop), ]

	# a crop that was reported more than once
	d5 <- aggregate(d5[c("harvest", "crop_amount_sold", "value")], d5[c("hhid", "field_id", "season", "crop")], sum)
	d6 <- aggregate(d6[-(1:3)], d6[c("hhid", "season", "crop")], sum)

	# total area with the crop; NA if the area of one of the fields is not known
	total <- aggregate(d["crop_area"], d[c("hhid", "season", "crop")], sum)
	names(total)[4] <- "total_area"
	d6 <- merge(d6, total, by=c("hhid", "season", "crop"))
	d6$fertilizer_used <- d6$fertilizer_cost > 0
	d6$pesticide_used <- d6$pesticide_cost > 0
	for (v in c("fertilizer_cost", "pesticide_cost", "OM_cost", "seed_cost")) {
		d6[[v]] <- d6[[v]] / d6$total_area
	}

	inputs <- c("fertilizer_cost", "pesticide_cost", "OM_cost", "seed_cost", "fertilizer_used", "pesticide_used")
	b <- merge(d[d$season == "B", ], d5, by=c("hhid", "field_id", "season", "crop"), all.x=TRUE)
	b$total_area <- b$crop_area
	ac <- merge(d[d$season != "B", setdiff(names(d), inputs)], d6, by=c("hhid", "season", "crop"), all.x=TRUE)
	d <- carobiner::bindr(b, ac)

	d$yield <- ifelse(d$harvest > 0, d$harvest / d$total_area, NA)
	d$crop_price <- ifelse(d$crop_amount_sold > 0 & d$value > 0, d$value / d$crop_amount_sold, NA)
	# prices below 10 or above 5000 RWF per kg are for another unit
	d$crop_price[d$crop_price < 10 | d$crop_price > 5000] <- NA
	d$currency <- "RWF"

### sweetpotato module, by field and season
	g <- list()
	for (s in c("a", "b", "c")) {
		id <- r3[[c(a="d01_ga", b="d01_gb", c="d01_gc")[s]]]
		x <- data.frame(
			hhid = as.character(r3$hhid),
			field_id = id,
			season = toupper(s),
			crop = "sweetpotato",
			flesh_color = paste0(ifelse(r3[[paste0("g114", s)]] %in% 1, "white;", ""), ifelse(r3[[paste0("g115", s)]] %in% 1, "yellow;", ""), ifelse(r3[[paste0("g116", s)]] %in% 1, "orange;", "")),
			seed_source = c("own farm", "neighbor", "neighbor", "purchased from neighbor", "purchased from neighbor", "government or NGO", "purchased from government or NGO", "vine multiplier", "purchased from vine multiplier", "processor", "purchased from processor", "market")[r3[[paste0("g118", s)]]],
			sp_irrigated = r3[[paste0("g107", s)]] == 1,
			sp_manure = r3[[paste0("g108a", s)]] %in% 1 | r3[[paste0("g108b", s)]] %in% 1
		)
		g[[s]] <- x[id != "", ]
	}
	g <- do.call(rbind, g)
	g$flesh_color <- ifelse(g$flesh_color == "", NA, gsub(";$", "", g$flesh_color))
	g <- g[!duplicated(g[c("hhid", "field_id", "season")]), ]
	d <- merge(d, g, by=c("hhid", "field_id", "season", "crop"), all.x=TRUE)
	d$irrigated <- ifelse(is.na(d$sp_irrigated), d$irrigated, d$sp_irrigated)
	d$OM_used <- ifelse(is.na(d$OM_used), d$sp_manure, d$OM_used)
	d$OM_type <- ifelse(is.na(d$OM_used), NA, ifelse(d$OM_used, "farmyard manure", "none"))

### limits
	# per hectare values are not reliable for less than 50 m2
	small <- which(d$total_area < 0.005 | (is.na(d$total_area) & d$crop_area < 0.005))
	for (v in c("yield", "fertilizer_cost", "pesticide_cost", "OM_cost", "seed_cost")) {
		d[small, v] <- ifelse(d[small, v] > 0, NA, d[small, v])
	}
	small <- which(d$field_size < 0.005)
	for (v in c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "OM_amount", "seed_rate", "labour")) {
		d[small, v] <- ifelse(d[small, v] > 0, NA, d[small, v])
	}
	# not possible, probably a wrong unit
	d$OM_amount[d$OM_amount > 100000] <- NA
	d$seed_rate[d$seed_rate > 5000] <- NA
	d[which(d$fertilizer_amount > 2000), c("fertilizer_amount", "N_fertilizer", "P_fertilizer")] <- NA
	# limits for possible yields (kg/ha), as in the Super Foods surveys
	dry <- d$crop %in% grains
	d$yield[d$yield < ifelse(dry, 50, 200)] <- NA
	d$yield[d$yield > ifelse(d$crop %in% pulses, 6000, ifelse(dry, 12000, 60000))] <- NA
	d[c("harvest", "total_area", "value", "sp_irrigated", "sp_manure")] <- NULL

	parts <- c(maize="grain", rice="grain", sorghum="grain", wheat="grain", "finger millet"="grain",
		"common bean"="seed", pea="seed", soybean="seed", groundnut="seed", sunflower="seed", sesame="seed", coffee="seed",
		sweetpotato="roots", cassava="roots", taro="roots", carrot="roots", beetroot="roots", potato="tubers", yam="tubers",
		cabbage="leaves", amaranth="leaves", vegetable="leaves", leek="leaves", onion="bulbs", sugarcane="stems", "green bean"="pod",
		"napier grass"="aboveground biomass", banana="fruit", pineapple="fruit", tomato="fruit", "chili pepper"="fruit", "bell pepper"="fruit",
		"african eggplant"="fruit", pumpkin="fruit", "passion fruit"="fruit", avocado="fruit", papaya="fruit", mango="fruit", orange="fruit",
		"tree tomato"="fruit", zucchini="fruit")
	d$yield_part <- unname(parts[d$crop])
	d$yield_isfresh <- TRUE

	d <- merge(d, dhh, by="hhid")
	# one survey; use adm3 to group households
	d$trial_id <- "Rwanda_SUSTAIN_2015"
	d$country <- "Rwanda"
	d$survey_year <- as.integer(substr(d$interview_date, 1, 4))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# points in the districts
	geo <- data.frame(
		adm2 = c("Gakenke", "Gicumbi", "Kamonyi", "Kayonza", "Muhanga", "Ruhango", "Rulindo", "Rwamagana"),
		latitude = c(-1.7000, -1.5764, -2.0167, -1.8500, -2.0833, -2.2333, -1.7500, -1.9487),
		longitude = c(29.7833, 30.0675, 29.9000, 30.6500, 29.7500, 29.7833, 29.9833, 30.4347),
		geo_uncertainty = 20000
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$location <- d$adm3
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# extension_access: did the household receive advice about sweetpotato from an extension agent?
# farmer_group: is the household a member of a farmer group?
# survey_group: project partner that the household worked with, "spillover", "dropout" or "control"
# in_baseline: was the household interviewed for the baseline survey in 2011?

## NEW VALUES
# season: A (September to January), B (February to June), C (July to September); the seasons of Rwanda

carob_script <- function(path) {

"
Dataset for: Rwanda Super Foods Project Endline Survey

Rwanda Sweetpotato Super Foods Project Endline Survey  This endline survey was designed to collect data that was to be used for assessment of impact the project had on the beneficiaries. Rwanda Super Foods Project was focused on developing economically viable sweetpotato processed product value chains. The intervention had four specific objectives namely to:  1. Develop a sweetpotato value chain based on contracting fresh roots from individual farmers. The procured roots are then boiled and mashed at the SE factory or other new processors.   2. Develop a sweetpotato value chain based on farmer group formation, value-addition via processing by linking the groups to final processors.   3. Support technology development and dissemination for high value white and orange- fleshed sweetpotato product value chains, and to evaluate the change in consumer acceptance of sweetpotato based products.
"

issues <- "
	Sweetpotato yield is estimated from the usual harvest per day, week or month and the number of harvest months; no total was asked.
	These sweetpotato yields are uncertain: they agree poorly with the amounts sold (rank correlation 0.21; 17% of the sellers sold more than they harvested).
	Sweetpotato of season B was partly still in the field, so that yields of that season may be incomplete.
	About 400 harvests of maize, beans and other grains reported as unshelled have no yield, although they are as high as the shelled ones.
	21 households with a baseline hhid say that they were not interviewed in 2011, and 101 with a new hhid say that they were.
"

notes <- "
	One record per household x season x plot x crop: sweetpotato, and the two most important other crops, July 2013 to June 2014.
	Baseline: doi:10.21223/P3/72YL8Q. 372 households have the same hhid; 340 of these are also in the same village.
	To link the surveys, use hhid where in_baseline is TRUE, hhid is 596 or lower and the location is the same.
	Area unit 2 'Acres' (5 other crop and 3 sweetpotato records) is taken as ares, as in the baseline; acres would give far too low yields.
	Local units: sp_conv.dta of the baseline for sweetpotato; units without a sourced weight for that crop have no yield.
	Per-hectare values are NA for areas below 0.005 ha (50 m2); these are many times higher than on other plots.
	Yields that are not possible are NA (see the limits in the script). A harvest of zero is NA.
	The grade of NPK is not stated, so that N, P and K are NA where it was used.
	OM_amount and labour_cost of sweetpotato are totals of the household divided by the area of all its sweetpotato plots.
	crop_amount_sold and crop_price are for the household and crop (sweetpotato: by season), and repeated for each plot.
	TLU is computed from cattle, sheep, goats and pigs, June 2014; households without a livestock record have 0.
	Sweetpotato in the module for other crops (8 records) and 6 exact copies of sweetpotato records were left out.
	Coordinates are for the district; there is no GPS position in the data.
	NOT PROCESSED: total harvest of crops without an area (cropprod_2), days of hired labour (not clear if per person).
	NOT PROCESSED: vines received and given, favourite varieties, contracts, storage, shocks, assets.
	NOT PROCESSED: diets, nutrition knowledge, attitudes, food security.
"

	uri <- "doi:10.21223/P3/IPJKPG"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=7,
		data_organization = "CIP",
		publication = NA,
		project = "Rwanda Super Foods",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "RW_sf_end_coverpage.dta"]
	f2 <- ff[basename(ff) == "RW_sf_end_pg2_demog_adult.dta"]
	f3 <- ff[basename(ff) == "RW_sf_end_pg5_cropprod_1.dta"]
	f4 <- ff[basename(ff) == "RW_sf_end_pg12_trade_relation_1.dta"]
	f5 <- ff[basename(ff) == "RW_sf_end_pg8_sp_prod_2.dta"]
	f6 <- ff[basename(ff) == "RW_sf_end_pg6_cropprod_3.dta"]
	f7 <- ff[basename(ff) == "RW_sf_end_pg7_othercrop_sales.dta"]
	f8 <- ff[basename(ff) == "RW_sf_end_pg9_sp_sales.dta"]
	f9 <- ff[basename(ff) == "RW_sf_end_pg13_sp_labr_1.dta"]
	f10 <- ff[basename(ff) == "RW_sf_end_pg13_sp_labr_2.dta"]
	f11 <- ff[basename(ff) == "RW_sf_end_pg20_shocks_credit.dta"]
	f12 <- ff[basename(ff) == "RW_sf_end_pg21_livestock.dta"]

	# numeric codes are used, as in the questionnaire
	r1 <- haven::zap_labels(haven::read_dta(f1))
	r2 <- haven::zap_labels(haven::read_dta(f2))
	r3 <- haven::zap_labels(haven::read_dta(f3))
	r4 <- haven::zap_labels(haven::read_dta(f4))
	r5 <- haven::zap_labels(haven::read_dta(f5))
	r6 <- haven::zap_labels(haven::read_dta(f6))
	r7 <- haven::zap_labels(haven::read_dta(f7))
	r8 <- haven::zap_labels(haven::read_dta(f8))
	r9 <- haven::zap_labels(haven::read_dta(f9))
	r10 <- haven::zap_labels(haven::read_dta(f10))
	r11 <- haven::zap_labels(haven::read_dta(f11))
	r12 <- haven::zap_labels(haven::read_dta(f12))

### codes
	crops <- c("1"="maize", "2"="rice", "3"="sorghum", "4"="cassava", "5"="sweetpotato", "9"="sweetpotato", "6"="common bean",
		"7"="groundnut", "8"="banana", "10"="potato", "11"="tobacco", "12"="chili pepper", "13"="chili pepper",
		"14"="pineapple", "15"="sunflower", "17"="sugarcane", "22"="vegetable", "25"="amaranth", "23"="papaya", "26"="mango", "27"="taro", "28"="tomato",
		"30"="finger millet", "40"="carrot", "42"="african eggplant", "43"="cucumber", "47"="mung bean",
		"48"="pigeon pea", "50"="pea", "51"="cabbage", "53"="pumpkin", "58"="tea", "62"="soybean",
		# millet in Rwanda is finger millet
		"70"="pear", "84"="avocado", "85"="taro", "71"="finger millet", "86"="passion fruit", "92"="yam", "124"="strawberry", "127"="taro",
		"128"="wheat", "130"="coffee", "131"="green bean")
	tenure <- c("1"="owned", "2"="rented in", "3"="borrowed")
	control <- c("0"="female", "1"="male", "2"="both")
	# m2, are, ha, are. Code 2 is labelled "Acres", see notes
	ha <- c("1"=0.0001, "2"=0.01, "3"=1, "4"=0.01)
	# kg per unit of manure; local units from the sheet "Measurements" of the baseline questionnaire
	kg_manure <- c("1"=1, "3"=100, "4"=90, "5"=70, "6"=60, "7"=50, "8"=25, "9"=10, "15"=1000,
		"20"=20, "21"=45, "22"=100, "23"=3500, "24"=7000, "25"=7000)
	# kg per unit of maize, bean and potato; bags have their nominal weight
	kg_bag <- c("1"=1, "3"=100, "4"=90, "5"=70, "6"=60, "7"=50, "8"=25, "9"=10, "15"=1000, "30"=0.001)
	# kg per unit of other crops
	kg_crop <- kg_bag[c("1", "15", "30")]
	# kg per unit of sweetpotato, from sp_conv.dta of the baseline
	kg_sp <- c("1"=1, "2"=1.5, "3"=70, "4"=63, "5"=49, "6"=42, "7"=35, "8"=17, "9"=7, "10"=18, "11"=12.6, "12"=6.3,
		"13"=3.045, "14"=0.63, "15"=1000, "16"=350, "18"=16, "20"=20, "21"=10, "22"=5, "25"=8000, "30"=0.001)

### household
	month <- as.integer(r1$a17b)
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = c("Amajyaruguru", "Amajyepfo")[r1$prov + 1],
		adm2 = r1$a02a,
		adm3 = carobiner::fix_name(r1$a03a, "title"),
		location = carobiner::fix_name(r1$a04a, "title"),
		# all other interviews were in August and September
		interview_date = ifelse(month %in% 8:9, sprintf("2014-%02d-%02d", month, as.integer(r1$a17a)), "2014"),
		# 1 is a man, 2 to 4 a woman
		sex = c("male", "female", "female", "female")[r1$a07],
		hh_size = r1$a08b1,
		farmer_group = r1$a08b3 == 1,
		survey_group = c("control", "YWCA", "Imbaraga", "spillover", "dropout", "Urwibutso")[r1$a08],
		in_baseline = r1$a16 == 1,
		# farms are between 1300 and 3000 m; zero and negative values are missing
		elevation = ifelse(r1$a15e > 1000 & r1$a15e < 3000, r1$a15e, NA)
	)

	# two households have two heads; the first is used
	head <- r2[r2$b4 == 1, ]
	head <- head[!duplicated(head$hhid), ]
	d2 <- data.frame(
		hhid = as.character(head$hhid),
		age = ifelse(head$b5 > 1900, 2014 - head$b5, NA),
		# 0 to 6 is primary 0 to 6 and 7 to 12 is secondary 1 to 6; above that there are only levels
		education_years = ifelse(head$b8 %in% 0:12, head$b8, ifelse(head$b8 == 20, 0, NA))
	)

	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		farmland_owned = r3$e07 * ha[as.character(r3$e07a)],
		cropland_used = r3$e08 * ha[as.character(r3$e08a)],
		farmland_rentedin = ifelse(r3$e09a == -8, 0, r3$e09 * ha[as.character(r3$e09a)])
	)
	# more than 20 ha is a wrong unit
	d3$farmland_owned[d3$farmland_owned <= 0 | d3$farmland_owned > 20] <- NA
	d3$cropland_used[d3$cropland_used <= 0 | d3$cropland_used > 20] <- NA
	# number of fields in upland and lowland; one household has 368
	d3a <- data.frame(
		hhid = as.character(r3$hhid),
		season = rep(c("A", "B", "C"), each=nrow(r3)),
		n_fields = as.integer(c(pmax(r3$e03a, 0) + pmax(r3$e03c, 0), pmax(r3$e01a, 0) + pmax(r3$e01c, 0), pmax(r3$e05a, 0) + pmax(r3$e05c, 0)))
	)
	d3a$n_fields[d3a$n_fields == 0 | d3a$n_fields > 50] <- NA

	d4 <- data.frame(
		hhid = as.character(r4$hhid),
		# rated the information from the extension agent; not asked if there was no information
		extension_access = ifelse(r4$k14e == -9, NA, r4$k14e > 0)
	)
	d11 <- data.frame(
		hhid = as.character(r11$hhid),
		# received credit from July 2013 to June 2014
		credit_access = r11$q02 == 1
	)
	# cattle, sheep, goats, pigs
	tlu <- c("2"=0.7, "3"=0.1, "4"=0.1, "1"=0.2)
	d12 <- data.frame(
		hhid = as.character(r12$hhid),
		TLU = pmax(r12$r08, 0) * tlu[as.character(r12$r00a)]
	)
	d12 <- aggregate(TLU ~ hhid, d12, sum)

	dhh <- merge(d1, d2, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d3, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d4, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d11, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d12, by="hhid", all.x=TRUE)
	dhh$TLU[is.na(dhh$TLU)] <- 0

### sweetpotato plots
	months <- r5[, paste0("g20", letters[1:12])]
	n_major <- rowSums(months == 2)
	n_minor <- rowSums(months == 1)
	# harvests per month from harvests per day, week or month
	per_month <- c("1"=365/12, "2"=52/12, "3"=1)
	major <- r5$g21a * per_month[as.character(r5$g21b)] * r5$g22a * kg_sp[as.character(r5$g22b)]
	minor <- r5$g23a * per_month[as.character(r5$g23b)] * r5$g24a * kg_sp[as.character(r5$g24b)]

	d5 <- data.frame(
		hhid = as.character(r5$hhid),
		season = c("A", "B", "C")[r5$season],
		field_id = paste0("sp", r5$plotloc, "_", r5$field),
		crop = "sweetpotato",
		field_size = r5$g10 * ha[r5$g11],
		harvest = ifelse(n_major == 0, 0, n_major * major) + ifelse(n_minor == 0, 0, n_minor * minor),
		landscape_position = c("near house", "upland", "lowland")[r5$plotloc],
		flesh_color = paste0(ifelse(r5$g12 == 1, "white;", ""), ifelse(r5$g13 == 1, "yellow;", ""), ifelse(r5$g14 == 1, "orange;", "")),
		land_tenure = tenure[r5$g16],
		seed_source = c("own farm", "neighbor", "neighbor", "purchased from neighbor", "purchased from neighbor", "government or NGO", "purchased from government or NGO", "vine multiplier", "purchased from vine multiplier", "processor", "purchased from processor", "market", "other")[replace(r5$g18, r5$g18 < 0, NA)]
	)
	d5$seed_source[r5$g18a == 1] <- "farmer group"
	d5$flesh_color <- ifelse(d5$flesh_color == "", NA, gsub(";$", "", d5$flesh_color))
	# exact copies
	d5 <- d5[!duplicated(d5), ]

	# inputs for all sweetpotato of the household
	d9 <- data.frame(
		hhid = as.character(r9$hhid),
		hired_labour = r9$l01 > 0,
		hired_sp = r9$l06 == 1,
		OM_used = ifelse(r9$l18 < 0, NA, r9$l18 > 0),
		OM_amount = ifelse(r9$l18 == 0, 0, ifelse(r9$l18 > 0, r9$l18 * kg_manure[as.character(r9$l19)], NA)),
		fertilizer_used = ifelse(r9$l24 < 0, NA, r9$l24 > 0),
		insecticide_used = r9$l28 > 0
	)
	# paid to temporary men and women, all activities; -8 is none, -9 is missing
	pay <- data.frame(
		hhid = as.character(r10$hhid),
		labour_cost = ifelse(r10$l10 == -9 | r10$l15 == -9, NA, pmax(r10$l10, 0) + pmax(r10$l15, 0))
	)
	pay <- aggregate(pay["labour_cost"], pay["hhid"], sum)
	d9 <- merge(d9, pay, by="hhid", all.x=TRUE)
	d9$labour_cost[!d9$hired_sp] <- 0
	sp_area <- aggregate(field_size ~ hhid, d5, sum)
	d9 <- merge(d9, sp_area, by="hhid", all.x=TRUE)
	d9$OM_amount <- d9$OM_amount / d9$field_size
	d9$labour_cost <- d9$labour_cost / d9$field_size
	d9$OM_type <- ifelse(d9$OM_used, "farmyard manure", "none")
	# product and amount are only known for a few households
	d9$fertilizer_type <- ifelse(d9$fertilizer_used, "unknown", "none")
	d9$fertilizer_amount <- d9$N_fertilizer <- d9$P_fertilizer <- d9$K_fertilizer <- ifelse(d9$fertilizer_used, NA, 0)

	d5 <- merge(d5, d9[setdiff(names(d9), c("field_size", "hired_labour", "hired_sp"))], by="hhid", all.x=TRUE)

### other crops
	crop <- unname(crops[as.character(r6$e15)])
	bags <- crop %in% c("maize", "common bean", "potato")
	unit <- as.character(r6$e35)
	area <- ifelse(r6$e16 > 0, r6$e16 * ha[r6$e17], NA)
	grain <- crop %in% c("maize", "sorghum", "common bean", "pea", "soybean", "sunflower")
	seed <- as.numeric(r6$e23)
	manured <- ifelse(r6$e31 == -9, NA, r6$e31 > 0)
	fertilized <- r6$e26 == 1

	# DAP, NPK, urea, other; the grade of NPK is not known
	product <- c("DAP", "NPK", "urea", "unknown")
	N <- c(0.18, NA, 0.46, NA)
	P <- c(0.46 / 2.29, NA, 0, NA)
	K <- c(0, NA, 0, NA)
	type1 <- ifelse(r6$e27 > 0, r6$e27, NA)
	type2 <- ifelse(r6$e27a > 0, r6$e27a, NA)
	kg1 <- ifelse(!fertilized, 0, ifelse(r6$e29 == 1 & as.numeric(r6$e28) > 0, as.numeric(r6$e28), NA)) / area
	kg2 <- ifelse(is.na(type2), 0, ifelse(r6$e29a == 1 & as.numeric(r6$e28a) > 0, as.numeric(r6$e28a), NA)) / area

	d6 <- data.frame(
		hhid = as.character(r6$hhid),
		season = c("A", "B", "C")[r6$season],
		field_id = paste0("crop", r6$crop_imp),
		crop = crop,
		field_size = area,
		harvest = r6$e34 * ifelse(bags, kg_bag[unit], kg_crop[unit]),
		farmer_gender = control[replace(r6$e19, r6$e19 < 0 | r6$e19 == 3, NA) + 1],
		land_tenure = tenure[replace(r6$e20, r6$e20 < 0, NA)],
		variety_type = c("local", "improved")[replace(r6$e22, r6$e22 < 0, NA) + 1],
		intercropped = r6$e18 != -8,
		intercrops = ifelse(r6$e18 == -8, "none", crops[as.character(r6$e18)]),
		seed_rate = ifelse(r6$e24 == 1 & seed > 0, seed / area, NA),
		seed_price = ifelse(r6$e24 == 1 & as.numeric(r6$e25) > 0, as.numeric(r6$e25), NA),
		fertilizer_used = fertilized,
		fertilizer_type = ifelse(!fertilized, "none", ifelse(is.na(type2) | type1 == type2, product[type1], paste0(product[pmin(type1, type2)], ";", product[pmax(type1, type2)]))),
		fertilizer_amount = kg1 + kg2,
		fertilizer_price = ifelse(r6$e29 == 1 & as.numeric(r6$e30) > 0, as.numeric(r6$e30), NA),
		N_fertilizer = ifelse(fertilized, kg1 * N[type1] + ifelse(is.na(type2), 0, kg2 * N[type2]), 0),
		P_fertilizer = ifelse(fertilized, kg1 * P[type1] + ifelse(is.na(type2), 0, kg2 * P[type2]), 0),
		K_fertilizer = ifelse(fertilized, kg1 * K[type1] + ifelse(is.na(type2), 0, kg2 * K[type2]), 0),
		OM_used = manured,
		OM_type = ifelse(manured, "farmyard manure", "none"),
		OM_amount = ifelse(r6$e31 == 0, 0, ifelse(r6$e31 > 0, r6$e31 * kg_manure[as.character(r6$e32)], NA)) / area
	)
	# not threshed or shelled, or harvested green (e37 is 1 for shelled)
	d6$harvest[grain & r6$e37 != 1] <- NA
	# July 2013 to June 2014, and up to the interviews in August and September 2014 for season B
	m <- as.integer(r6$e36)
	year <- ifelse(d6$season == "A", ifelse(m >= 9, 2013, 2014), ifelse(d6$season == "B", ifelse(m %in% 2:8, 2014, NA), ifelse(m >= 7, 2013, 2014)))
	d6$harvest_date <- ifelse(m > 0 & !is.na(year), sprintf("%d-%02d", as.integer(year), m), NA)
	# already in the sweetpotato module
	d6 <- d6[!is.na(d6$crop) & d6$crop != "sweetpotato", ]

### sales by household and crop
	# 8888 is a missing value code
	crop <- unname(crops[as.character(r7$crop)])
	unit <- as.character(r7$f05)
	kg <- ifelse(crop %in% c("maize", "common bean", "potato"), kg_bag[unit], kg_crop[unit])
	d7 <- data.frame(
		hhid = as.character(r7$hhid),
		crop = crop,
		crop_amount_sold = ifelse(r7$f04 == 8888, NA, r7$f04 * kg),
		crop_price = r7$f06 / kg
	)
	d7 <- merge(d7, data.frame(season = c("A", "B", "C")))
	kg <- kg_sp[as.character(r8$h08)]
	d8 <- data.frame(
		hhid = as.character(r8$hhid),
		crop = "sweetpotato",
		crop_amount_sold = r8$h07 * kg,
		crop_price = r8$h09 / kg,
		season = c("A", "B", "C")[r8$season]
	)
	d8 <- rbind(d7[!(d7$crop %in% "sweetpotato") & !is.na(d7$crop), ], d8)
	# prices below 10 or above 5000 RWF per kg are for another unit
	d8$crop_price[d8$crop_price < 10 | d8$crop_price > 5000] <- NA
	d8a <- aggregate(d8["crop_amount_sold"], d8[c("hhid", "crop", "season")], sum)
	d8b <- aggregate(d8["crop_price"], d8[c("hhid", "crop", "season")], median, na.rm=TRUE)
	d8 <- merge(d8a, d8b, by=c("hhid", "crop", "season"))

### combine
	d <- carobiner::bindr(d5, d6)
	d <- merge(d, d8, by=c("hhid", "crop", "season"), all.x=TRUE)
	d <- merge(d, dhh, by="hhid")
	d <- merge(d, d3a, by=c("hhid", "season"), all.x=TRUE)
	d <- merge(d, d9[c("hhid", "hired_labour", "hired_sp")], by="hhid", all.x=TRUE)
	d$hired_labour <- ifelse(d$crop == "sweetpotato", d$hired_sp, d$hired_labour)
	d$hired_sp <- NULL
	d$currency <- "RWF"

	d$yield <- d$harvest / d$field_size
	d$harvest <- NULL
	# more than 20 ha is a wrong unit
	d$field_size[d$field_size > 20] <- NA
	d$yield[is.na(d$field_size)] <- NA
	# per hectare values are not reliable for less than 50 m2
	small <- which(d$field_size < 0.005)
	for (v in c("yield", "seed_rate", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "OM_amount", "labour_cost")) {
		d[small, v] <- ifelse(d[small, v] > 0, NA, d[small, v])
	}
	# not possible, probably a wrong unit
	d$OM_amount[d$OM_amount > 100000] <- NA
	d$seed_rate[d$seed_rate > 5000] <- NA
	d[which(d$fertilizer_amount > 2000), c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	# limits for possible yields (kg/ha), the same in the baseline survey
	dry <- d$crop %in% c("maize", "rice", "sorghum", "wheat", "finger millet", "common bean", "pea", "soybean", "groundnut", "pigeon pea", "mung bean", "coffee", "sunflower")
	pulse <- d$crop %in% c("common bean", "pea", "soybean", "groundnut", "pigeon pea", "mung bean")
	d$yield[d$yield < ifelse(dry, 50, 200)] <- NA
	d$yield[d$yield > ifelse(pulse, 6000, ifelse(dry, 12000, 60000))] <- NA

	parts <- c(maize="grain", rice="grain", sorghum="grain", wheat="grain", "finger millet"="grain",
		"common bean"="seed", pea="seed", soybean="seed", groundnut="seed", "pigeon pea"="seed", "mung bean"="seed",
		# not stated if these are cherries or beans
		coffee="seed", sunflower="seed",
		sweetpotato="roots", cassava="roots", taro="roots", carrot="roots", potato="tubers", yam="tubers",
		tobacco="leaves", tea="leaves", cabbage="leaves", amaranth="leaves", vegetable="leaves", sugarcane="stems", "green bean"="pod",
		banana="fruit", pineapple="fruit", tomato="fruit", "chili pepper"="fruit", "african eggplant"="fruit",
		pumpkin="fruit", mango="fruit", pear="fruit", "passion fruit"="fruit", strawberry="fruit")
	d$yield_part <- unname(parts[d$crop])
	d$yield_isfresh <- TRUE

	# one survey; use location or adm3 to group households
	d$trial_id <- "Rwanda_SuperFoods_2014"
	d$country <- "Rwanda"
	d$survey_year <- 2014L
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$adm3 <- carobiner::replace_values(d$adm3, c("Gachurabwenge", "Nyarusanye", "Syeza"), c("Gacurabwenge", "Nyarusange", "Cyeza"))

	# points in the districts
	geo <- data.frame(
		adm2 = c("Burera", "Gakenke", "Kamonyi", "Muhanga", "Rulindo"),
		latitude = c(-1.4833, -1.7000, -2.0167, -2.0833, -1.7500),
		longitude = c(29.8333, 29.7833, 29.9000, 29.7500, 29.9833),
		geo_uncertainty = 20000
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

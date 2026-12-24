# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: seaweed, wattle, breadfruit, bilimbi, custard apple, god fruit, mitobo, tungamaa, monkeybread, firewood/fodder, medicinal plant, fence tree, other, reported other-specify crop names are kept in lowercase, belin, belini, helimu, hina, hoho, karanga miti, kinyobwa, limao, maduma, mafurisi, mafyulisi, mafyurisi, magogwe, makatapela, malimbe, manjano, mapeska, maprauni, marando, masiawara, masongole, mastaferi, matakafeli, matikiti, matunda, matunda jiwe, mayunga, michujamaji, mifurisi, mihanda, mihogo mpira, mihumula, mikabera, mikambokambo, mikaranga, mironge, misambia, mistafeli, mistakafeli, mitalali, miti ya asili, miti ya kamba, miti ya migunga, miti ya miyuguyu, miti ya mpome, miti ya uzio, mitogo, mivinje, mjohoro, mkaranga, mnyele, mpinigesi, msambia, msanda, msitaferi, mti wa mkonze, mubungo, muhama, ndopi, ndundasa, ndunyasa, nduu, nzanza, pasion, peini, pinigesi, skuma, songwi, sorofaji, stakafeli, steria-majani ya ng'ombe, sukuma, tarali, tikiti, tunda mungu, udawi, upupu, oyster nut, sand apricot
# yield_part: bolls, latex
# fertilizer_type: MRP
# irrigation_method: other
# irrigation_source: other

## NEW VARIABLES
# harvest_area: harvested area of the crop, in hectares.

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2012-2013, Wave 3

The main objective of the NPS is to provide high-quality household-level data to the Tanzanian government and other stakeholders for monitoring poverty dynamics, tracking the progress of the MKUKUTA II poverty reduction strategy1, and to evaluate the impact of other major, national level government policy initiatives. As an integrated survey covering a number of different socioeconomic factors, it compliments other more narrowly focused survey efforts, such as the Demographic and Health Survey on health, the Integrated Labour Force Survey on labour markets, the Household Budget Survey on expenditure, and the National Sample Census of Agriculture. Secondly, as a panel household survey in which the same households are revisited over time, the NPS allows for the study of poverty and welfare transitions and the determinants of living standard changes.
"

	issues <- "
	Unfinished annual harvests are left without yield or expected yield.
	NPK and Minjingu rock phosphate grades are not stated.
	Plot fertilizer is repeated on each crop row and is not split across intercrops.
	Repeated plot-crop rows disagree on harvest quantity; both rows are kept.
	One code 68 fruit row is named FENESI; the crop list calls code 68 pomelo.
	One short-rain code 45 row is named KARANGA; the crop list calls code 45 coconut.
	The CSV has no y3_rural labels; Dar households are all code 0.
	Harvest area exceeds plot area on some rows; kept as reported.
	Very small plot areas give extreme yields; kept as reported.
	Some published offset coordinates fall off land; kept as published.
	Three harvest households have no published coordinates.
	get_metadata returns an empty abstract; the catalog abstract is copied above.
"

	notes <- "
	Public coordinates are offset EA averages; the BID sets 2 km urban and 10 km rural.
	y3_rural 0 is treated as urban and 1 as rural, matching the Dar households.
	Region comes from the household file region name.
	District names are published; adm2 is omitted because many 2012 names are not current GADM names.
	Roster rows with no crop code are dropped; they have no crop name or harvest.
	Plot area uses GPS acres, otherwise farmer acres.
	Short-rain harvest plots use the short-rain roster area, otherwise the long-rain roster area.
	Harvest area and quantity are acres and kilograms on the questionnaire.
	Organic and inorganic fertilizer quantities are kilograms.
	First and second inorganic fertilizer quantities are summed.
	Well and borehole irrigation water are stored as groundwater.
	Pond or tank and river or stream are stored as surface water.
	Bucket, watering can, and hose irrigation are stored as manual.
	Crop codes follow the wave 3 questionnaire crop list.
	Papaw, star fruit, and date are stored as papaya, carambola, and date.
	Other crops use the reported crop name.
	Permanent-crop harvest is kilograms and has no harvested area, so yield is not computed.
	The short-rain plot-detail dictionary repeats long-rain wording; the file is the short-rain section.
	MISSING: planting date, harvest year, harvest moisture.
	NOT PROCESSED: seed, labour, sales, livestock, household modules, pesticide quantity.
	NOT PROCESSED: tree counts, planting year, production-period dates, district name.
"

	uri <- "doi:10.48529/7vqv-5f71"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0,
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2012-2013, Wave 3. World Bank. https://doi.org/10.48529/7vqv-5f71"
	)

	find1 <- function(name) {
		hit <- ff[basename(ff) == name]
		# stopifnot(length(hit) == 1)
		hit
	}
	rd <- function(name) read.csv(find1(name), stringsAsFactors = FALSE, colClasses = "character")
	num <- function(x) {
		x <- trimws(as.character(x))
		x[x == ""] <- NA
		as.numeric(x)
	}

	r2a <- rd("AG_SEC_2A.csv")
	r2b <- rd("AG_SEC_2B.csv")
	r3a <- rd("AG_SEC_3A.csv")
	r3b <- rd("AG_SEC_3B.csv")
	r4a <- rd("AG_SEC_4A.csv")
	r4b <- rd("AG_SEC_4B.csv")
	r6a <- rd("AG_SEC_6A.csv")
	r6b <- rd("AG_SEC_6B.csv")
	rh <- rd("HH_SEC_A.csv")
	rg <- rd("HouseholdGeovars_Y3.csv")

	# stopifnot(!anyDuplicated(r2a[, c("y3_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r2b[, c("y3_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3a[, c("y3_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3b[, c("y3_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(rh$y3_hhid))
	# stopifnot(!anyDuplicated(rg$y3_hhid))
	# Blank crop codes are roster placeholders with no crop name or harvest.
	r4a <- r4a[r4a$zaocode != "", ]
	r4b <- r4b[r4b$zaocode != "", ]
	r6a <- r6a[r6a$zaocode != "", ]
	r6b <- r6b[r6b$zaocode != "", ]

	acre_ha <- 0.4046863
	# Crop codes from the wave 3 questionnaire crop list.
	crop_map <- c(
		"11" = "maize", "12" = "rice", "13" = "sorghum", "14" = "pearl millet",
		"15" = "finger millet", "16" = "wheat", "17" = "barley", "18" = "pepper",
		"19" = "seaweed", "21" = "cassava", "22" = "sweetpotato", "23" = "potato",
		"24" = "yam", "25" = "taro", "26" = "onion", "27" = "ginger",
		"31" = "common bean", "32" = "cowpea", "33" = "mung bean", "34" = "pigeon pea",
		"35" = "chickpea", "36" = "bambara groundnut", "37" = "pea", "38" = "malay apple",
		"39" = "carambola", "41" = "sunflower", "42" = "sesame", "43" = "groundnut",
		"44" = "oil palm", "45" = "coconut", "46" = "cashew", "47" = "soybean",
		"48" = "castor bean", "50" = "cotton", "51" = "tobacco", "52" = "pyrethrum",
		"53" = "sisal", "54" = "coffee", "55" = "tea", "56" = "cocoa", "57" = "rubber",
		"58" = "wattle", "59" = "kapok", "60" = "sugarcane", "61" = "cardamom",
		"62" = "jute", "63" = "tamarind", "64" = "cinnamon", "65" = "nutmeg",
		"66" = "cloves", "67" = "breadfruit", "68" = "pomelo", "69" = "jackfruit",
		"70" = "passion fruit", "71" = "banana", "72" = "avocado", "73" = "mango",
		"74" = "papaya", "75" = "pineapple", "76" = "orange", "77" = "grapefruit",
		"78" = "grape", "79" = "mandarin", "80" = "guava", "81" = "plum",
		"82" = "apple", "83" = "pear", "84" = "peach", "85" = "lemon",
		"86" = "cabbage", "87" = "tomato", "88" = "spinach", "89" = "carrot",
		"90" = "chili pepper", "91" = "amaranth", "92" = "pumpkin", "93" = "cucumber",
		"94" = "eggplant", "95" = "watermelon", "96" = "cauliflower", "97" = "durian",
		"98" = "bilimbi", "99" = "rambutan", "100" = "okra", "101" = "fiwi",
		"200" = "custard apple", "201" = "god fruit", "202" = "mitobo", "203" = "plum",
		"204" = "peach", "205" = "pomegranate", "210" = "date", "211" = "tungamaa",
		"212" = "vanilla", "300" = "tomato", "301" = "monkeybread", "302" = "bamboo",
		"303" = "firewood/fodder", "304" = "timber", "305" = "medicinal plant",
		"306" = "fence tree", "851" = "lime", "852" = "lemon", "998" = "other"
	)
	part_map <- c(
		maize = "grain", rice = "grain", sorghum = "grain", "pearl millet" = "grain",
		"finger millet" = "grain", wheat = "grain", barley = "grain", pepper = "seed",
		cassava = "roots", sweetpotato = "roots", potato = "tubers",
		yam = "tubers", taro = "roots", onion = "bulbs", ginger = "rhizome",
		"common bean" = "seed", cowpea = "seed", "mung bean" = "seed", "pigeon pea" = "seed",
		chickpea = "seed", "bambara groundnut" = "seed", pea = "seed", "malay apple" = "fruit",
		carambola = "fruit", sunflower = "seed", sesame = "seed", groundnut = "seed",
		"oil palm" = "fruit", coconut = "seed", cashew = "seed", soybean = "seed",
		"castor bean" = "seed", cotton = "bolls", tobacco = "leaves", pyrethrum = "flowers",
		sisal = "leaves", coffee = "seed", tea = "leaves", cocoa = "seed", rubber = "latex",
		jute = "stems", sugarcane = "stems", cardamom = "seed", tamarind = "fruit",
		cinnamon = "stems", nutmeg = "seed", cloves = "flowers", breadfruit = "fruit",
		pomelo = "fruit", jackfruit = "fruit", "passion fruit" = "fruit", banana = "fruit",
		avocado = "fruit", mango = "fruit", papaya = "fruit", pineapple = "fruit",
		orange = "fruit", grapefruit = "fruit", grape = "fruit", mandarin = "fruit",
		guava = "fruit", plum = "fruit", apple = "fruit", pear = "fruit", peach = "fruit",
		lemon = "fruit", cabbage = "leaves", tomato = "fruit", spinach = "leaves",
		carrot = "roots", "chili pepper" = "fruit", pumpkin = "fruit",
		cucumber = "fruit", eggplant = "fruit", watermelon = "fruit",
		cauliflower = "flowers", durian = "fruit", rambutan = "fruit", okra = "fruit",
		"custard apple" = "fruit", pomegranate = "fruit", date = "fruit",
		vanilla = "fruit", lime = "fruit", timber = "wood", "firewood/fodder" = "wood"
	)

	crop_name <- function(code, other) {
		code <- as.character(num(code))
		out <- unname(crop_map[code])
		other <- tolower(trimws(other))
		use_other <- code == "998" & !is.na(other) & other != ""
		out[use_other] <- other[use_other]
		out[is.na(out) | out == ""] <- NA
		out
	}
	area_ha <- function(gps, farmer) {
		ha <- num(gps) * acre_ha
		miss <- is.na(ha) | ha <= 0
		ha[miss] <- num(farmer)[miss] * acre_ha
		ha[!is.na(ha) & ha <= 0] <- NA
		ha
	}
	one_fert <- function(typ, kg) {
		typ <- num(typ)
		kg <- num(kg)
		n <- length(typ)
		lab <- c("1" = "DAP", "2" = "urea", "3" = "TSP", "4" = "CAN", "5" = "DAS", "6" = "NPK", "7" = "MRP")
		ftype <- unname(lab[as.character(typ)])
		nkg <- pkg <- skg <- rep(NA_real_, n)
		# Terminag grades: DAP 18-20.1-0, urea 46-0-0, TSP 0-19.23-0 with 2 S,
		# CAN 26-0-0, DAS 21-0-0 with 24 S. NPK and MRP grades are not stated.
		known <- !is.na(typ) & typ %in% 1:5 & !is.na(kg)
		nkg[known & typ == 1] <- kg[known & typ == 1] * 0.18
		pkg[known & typ == 1] <- kg[known & typ == 1] * 0.201
		skg[known & typ == 1] <- 0
		nkg[known & typ == 2] <- kg[known & typ == 2] * 0.46
		pkg[known & typ == 2] <- 0
		skg[known & typ == 2] <- 0
		nkg[known & typ == 3] <- 0
		pkg[known & typ == 3] <- kg[known & typ == 3] * 0.1923
		skg[known & typ == 3] <- kg[known & typ == 3] * 0.02
		nkg[known & typ == 4] <- kg[known & typ == 4] * 0.26
		pkg[known & typ == 4] <- 0
		skg[known & typ == 4] <- 0
		nkg[known & typ == 5] <- kg[known & typ == 5] * 0.21
		pkg[known & typ == 5] <- 0
		skg[known & typ == 5] <- kg[known & typ == 5] * 0.24
		data.frame(ftype = ftype, kg = kg, nkg = nkg, pkg = pkg, skg = skg, stringsAsFactors = FALSE)
	}
	fert_block <- function(used, typ1, kg1, used2, typ2, kg2, om_used, om_kg) {
		used <- num(used)
		used2 <- num(used2)
		n <- length(used)
		a <- one_fert(typ1, kg1)
		b <- one_fert(typ2, kg2)
		ftype <- rep(NA_character_, n)
		amt <- nkg <- pkg <- skg <- rep(NA_real_, n)
		none <- !is.na(used) & used == 2
		ftype[none] <- "none"
		amt[none] <- 0
		nkg[none] <- 0
		pkg[none] <- 0
		skg[none] <- 0
		on <- !is.na(used) & used == 1
		second <- on & !is.na(used2) & used2 == 1
		ftype[on] <- a$ftype[on]
		ftype[second] <- paste(a$ftype[second], b$ftype[second], sep = "; ")
		amt[on] <- a$kg[on]
		amt[second] <- a$kg[second] + b$kg[second]
		nkg[on] <- a$nkg[on]
		pkg[on] <- a$pkg[on]
		skg[on] <- a$skg[on]
		# A second product with an unknown grade leaves the plot nutrients missing.
		nkg[second] <- a$nkg[second] + b$nkg[second]
		pkg[second] <- a$pkg[second] + b$pkg[second]
		skg[second] <- a$skg[second] + b$skg[second]
		unknown <- second & (is.na(a$nkg) | is.na(b$nkg))
		nkg[unknown] <- NA
		pkg[unknown] <- NA
		skg[unknown] <- NA
		om_used <- num(om_used)
		om <- rep(NA, n)
		om[!is.na(om_used) & om_used == 1] <- TRUE
		om[!is.na(om_used) & om_used == 2] <- FALSE
		omkg <- num(om_kg)
		omkg[!is.na(om_used) & om_used == 2] <- 0
		data.frame(fertilizer_type = ftype, fert_kg = amt, N_kg = nkg, P_kg = pkg, S_kg = skg,
			OM_used = om, OM_kg = omkg, stringsAsFactors = FALSE)
	}
	irrig_block <- function(irr, method, source) {
		irr <- num(irr)
		method <- num(method)
		source <- num(source)
		n <- length(irr)
		irrigated <- rep(NA, n)
		irrigated[!is.na(irr) & irr == 1] <- TRUE
		irrigated[!is.na(irr) & irr == 2] <- FALSE
		im <- rep(NA_character_, n)
		im[!is.na(method) & method == 1] <- "flood"
		im[!is.na(method) & method == 2] <- "sprinkler"
		im[!is.na(method) & method == 3] <- "drip"
		im[!is.na(method) & method %in% c(4, 5)] <- "manual"
		im[!is.na(method) & method == 6] <- "other"
		src <- rep(NA_character_, n)
		src[!is.na(source) & source %in% c(1, 2)] <- "groundwater"
		src[!is.na(source) & source %in% c(3, 4)] <- "surface water"
		src[!is.na(source) & source == 5] <- "other"
		data.frame(irrigated = irrigated, irrigation_method = im, irrigation_source = src, stringsAsFactors = FALSE)
	}

	d2a <- data.frame(hhid = r2a$y3_hhid, plotnum = r2a$plotnum, field_size = area_ha(r2a$ag2a_09, r2a$ag2a_04), stringsAsFactors = FALSE)
	d2b <- data.frame(hhid = r2b$y3_hhid, plotnum = r2b$plotnum, field_size = area_ha(r2b$ag2b_20, r2b$ag2b_15), stringsAsFactors = FALSE)

	fa <- fert_block(r3a$ag3a_47, r3a$ag3a_48, r3a$ag3a_49, r3a$ag3a_54, r3a$ag3a_55, r3a$ag3a_56, r3a$ag3a_41, r3a$ag3a_42)
	ia <- irrig_block(r3a$ag3a_18, r3a$ag3a_19, r3a$ag3a_21)
	d3a <- data.frame(hhid = r3a$y3_hhid, plotnum = r3a$plotnum, fa, ia,
		biocide_used = ifelse(num(r3a$ag3a_60) == 1, TRUE, ifelse(num(r3a$ag3a_60) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)
	fb <- fert_block(r3b$ag3b_47, r3b$ag3b_48, r3b$ag3b_49, r3b$ag3b_54, r3b$ag3b_55, r3b$ag3b_56, r3b$ag3b_41, r3b$ag3b_42)
	ib <- irrig_block(r3b$ag3b_18, r3b$ag3b_19, r3b$ag3b_21)
	d3b <- data.frame(hhid = r3b$y3_hhid, plotnum = r3b$plotnum, fb, ib,
		biocide_used = ifelse(num(r3b$ag3b_60) == 1, TRUE, ifelse(num(r3b$ag3b_60) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)

	annual <- function(r, season, harvested, finished, qty, area, inter, name) {
		fin <- num(finished)
		kg <- num(qty)
		ha <- num(area) * acre_ha
		yld <- kg / ha
		# Finished harvest only. The remaining fraction is not used to build expected yield.
		yld[is.na(fin) | fin != 1] <- NA
		yld[is.na(ha) | ha <= 0] <- NA
		yld[num(harvested) == 2] <- NA
		data.frame(
			hhid = r$y3_hhid,
			plotnum = r$plotnum,
			crop_code = as.character(num(r$zaocode)),
			crop_raw = tolower(trimws(name)),
			crop = crop_name(r$zaocode, name),
			season = season,
			harvest_ha = ha,
			yield = yld,
			intercrop_flag = ifelse(num(inter) == 1, TRUE, ifelse(num(inter) == 2, FALSE, NA)),
			stringsAsFactors = FALSE
		)
	}
	d4a <- annual(r4a, "long rains", r4a$ag4a_19, r4a$ag4a_25, r4a$ag4a_28, r4a$ag4a_21, r4a$ag4a_04, r4a$zaoname)
	d4b <- annual(r4b, "short rains", r4b$ag4b_19, r4b$ag4b_25, r4b$ag4b_28, r4b$ag4b_21, r4b$ag4b_04, r4b$zaoname)

	perm <- function(r, name) {
		data.frame(
			hhid = r$y3_hhid,
			plotnum = r$plotnum,
			crop_code = as.character(num(r$zaocode)),
			crop_raw = tolower(trimws(name)),
			crop = crop_name(r$zaocode, name),
			season = NA_character_,
			harvest_ha = NA_real_,
			yield = NA_real_,
			intercrop_flag = NA,
			stringsAsFactors = FALSE
		)
	}
	d6a <- perm(r6a, r6a$ag6a_01)
	d6b <- perm(r6b, r6b$zaoname)

	d4a <- merge(d4a, d2a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4a <- merge(d4a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4b <- merge(d4b, d2b, by = c("hhid", "plotnum"), all.x = TRUE)
	miss_b <- is.na(d4b$field_size)
	d4b <- merge(d4b, d2a, by = c("hhid", "plotnum"), all.x = TRUE, suffixes = c("", "_a"))
	d4b$field_size[miss_b] <- d4b$field_size_a[miss_b]
	d4b$field_size_a <- NULL
	d4b <- merge(d4b, d3b, by = c("hhid", "plotnum"), all.x = TRUE)

	d6a <- merge(d6a, d2a, by = c("hhid", "plotnum"), all.x = TRUE)
	miss_6a <- is.na(d6a$field_size)
	d6a <- merge(d6a, d2b, by = c("hhid", "plotnum"), all.x = TRUE, suffixes = c("", "_b"))
	d6a$field_size[miss_6a] <- d6a$field_size_b[miss_6a]
	d6a$field_size_b <- NULL
	d6a <- merge(d6a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)

	d6b <- merge(d6b, d2b, by = c("hhid", "plotnum"), all.x = TRUE)
	miss_6b <- is.na(d6b$field_size)
	d6b <- merge(d6b, d2a, by = c("hhid", "plotnum"), all.x = TRUE, suffixes = c("", "_a"))
	d6b$field_size[miss_6b] <- d6b$field_size_a[miss_6b]
	d6b$field_size_a <- NULL
	d6b <- merge(d6b, d3b, by = c("hhid", "plotnum"), all.x = TRUE)

	d <- carobiner::bindr(d4a, d4b, d6a, d6b)
	dh <- data.frame(
		hhid = rh$y3_hhid,
		adm1 = carobiner::fix_name(rh$hh_a01_2, "title"),
		rural = num(rh$y3_rural),
		stringsAsFactors = FALSE
	)
	dgeo <- data.frame(
		hhid = rg$y3_hhid,
		longitude = num(rg$lon_dd_mod),
		latitude = num(rg$lat_dd_mod),
		stringsAsFactors = FALSE
	)
	d <- merge(d, dh, by = "hhid", all.x = TRUE)
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)
	d$adm1[d$adm1 == "Dar Es Salaam"] <- "Dar es Salaam"

	d$yield_part <- unname(part_map[d$crop])
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size
	known_k <- !is.na(d$fertilizer_type) & !grepl("NPK|MRP", d$fertilizer_type)
	d$K_fertilizer <- ifelse(known_k, 0, NA)
	d$OM_amount <- d$OM_kg / d$field_size
	d$country <- "Tanzania"
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_uncertainty <- NA_real_
	# y3_rural has no CSV labels. All Dar households are 0; wave 2 used 0 urban and 1 rural.
	d$geo_uncertainty[d$geo_from_source & d$rural == 0] <- 2000
	d$geo_uncertainty[d$geo_from_source & d$rural == 1] <- 10000
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$hhid, d$plotnum, sep = "_")
	d$field_id <- d$plot_id
	d$intercropped <- d$intercrop_flag
	# Harmonize documented spelling variants and local crop names.
	# Reference: https://www.tbs.go.tz/uploads/publications/en-1730886412-AFDC%2026%203069%20Leafy%20vegetables.pdf
	crop_alias <- c(
		"chainizi" = "chinese cabbage", "figiri" = "abyssinian cabbage", "kisamvu" = "cassava leaves",
		"matembele" = "sweetpotato", "mnavu" = "african nightshade", "ngogwe" = "african eggplant",
		"nyanya chungu" = "african eggplant", "nyanyachungu" = "african eggplant", "sukumawiki" = "kale",
		"vitunguu saumu" = "garlic"
	)
	alias <- match(d$crop, names(crop_alias))
	d$yield_part[d$crop %in% c("kisamvu", "matembele")] <- "leaves"
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://apps.worldagroforestry.org/treedb2/AFTPDFS/Telfairia_pedata.PDF
	# https://kamusi.mwanagenzi.com/kidahizo/zambarau
	# https://nutritionsource.hsph.harvard.edu/wp-content/uploads/2023/09/Tanzania-Food-Composition-Tables_Sept-2023-Update.pdf
	# https://nutritionsource.hsph.harvard.edu/wp-content/uploads/2023/09/Tanzania-Food-Composition-Tables_Sept-2023-Update.pdf (spelling variants)
	# https://plantuse.plantnet.org/en/Plant_names_in_Swahili
	# https://plantuse.plantnet.org/en/Tamarindus_indica_%28PROTA%29
	# https://publications.kibangurugeschools.ac.tz/documents/Mashami_Dictionary.pdf
	# https://www.bgci.org/wp/wp-content/uploads/2025/04/Useful-Trees-and-Shrubs-of-Tanzania.pdf
	# https://www.tfcg.org/wp-content/uploads/2018/05/TFCG-and-ICRAF-Landsapes-Mosaics-East-Usambara-biodiversity-report.pdf
	# https://www.unisg.it/assets/Sustainable-food-systems-through-diversification-indigenous-vegetables-SASS-III-report-ECDPM-2021-1.pdf
	# https://nutritionsource.hsph.harvard.edu/wp-content/uploads/2023/09/Tanzania-Food-Composition-Tables_Sept-2023-Update.pdf (spelling variants)
	# https://plantuse.plantnet.org/en/Plant_names_in_Swahili (mfurusadi, spelling variants)
	# https://www.tepu.co.tz/images/books/4/book8415php2c0YuF.pdf
	# https://elibrary.costech.or.tz/cgi-bin/koha/opac-retrieve-file.pl?id=74353daefddcec4beacb5e5c13ffa8d6
	# https://forvac.or.tz/wp-content/uploads/2020/03/Bamboo-Products.pdf
	# https://ora.ox.ac.uk/objects/uuid%3Add51f25e-41b9-4a4a-8b49-d7891b213550/files/m306e672c85c06bd3feee3c4c7da15d08
	# https://plantuse.plantnet.org/en/Plant_names_in_Swahili
	# https://www.tbs.go.tz/uploads/publications/en-1642731548-AFDC%207%20%28887%29%20CD3-Spices%20and%20condiments%20%CE%93%C3%87%C3%B6%20Nomenclature.pdf
	# https://infonet-biovision.org/sites/default/files/pdf/Useful%20Trees%20and%20Shrubs%20Tanzania%20red.pdf
	# https://plantuse.plantnet.org/en/Plant_names_in_Swahili
	crop_translation <- c(
		"kungu" = "indian almond",
		"mninga" = "african teak",
		"binzari" = "turmeric",
		"kunguminga" = "nutmeg",
		"mabungo" = "sand apricot",
		"magimbi" = "taro",
		"mianzi" = "bamboo",
		"mizeituni" = "olive",
		"mkungu" = "indian almond",
		"forosadi" = "mulberry",
		"nyanya mshumaa" = "african eggplant",
		"staferi" = "soursop",
		"fiwi" = "lablab",
		"kweme" = "oyster nut",
		"maboga" = "pumpkin",
		"mastafeli" = "soursop",
		"mikarafuu" = "cloves",
		"mikaratusi" = "eucalyptus",
		"mistaferi" = "soursop",
		"mistafli" = "soursop",
		"mizaituni" = "olive",
		"mstafeli" = "soursop",
		"mstaferi" = "soursop",
		"mzeituni" = "olive",
		"sitafeli" = "custard apple",
		"stafeli" = "soursop",
		"tembele" = "sweetpotato",
		"topetope" = "custard apple",
		"ukwaju" = "tamarind",
		"zaituni" = "olive",
		"zambarau" = "java plum",
		"zeituni" = "olive"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$yield_part[d$crop %in% "tembele"] <- "leaves"
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	key <- paste(d$hhid, d$plotnum, d$season, sep = "_")
	key[is.na(d$season)] <- paste(d$hhid[is.na(d$season)], d$plotnum[is.na(d$season)], "permanent", sep = "_")
	for (i in split(seq_along(key), key)) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = "; ")
		} else if (all(is.na(d$intercropped[i]))) {
			d$intercropped[i] <- FALSE
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plotnum, ifelse(is.na(d$season), "permanent", d$season), d$crop_code, d$crop, d$crop_raw, sep = "_"))

	d$harvest_area <- d$harvest_ha

	d[c("N_kg", "OM_kg", "P_kg", "S_kg", "crop_code", "crop_raw", "fert_kg", "harvest_ha", "intercrop_flag", "plotnum", "rural")] <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

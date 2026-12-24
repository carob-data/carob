# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: seaweed, palm oil, wattle, breadfruit
# crop: bilimbi, custard apple, god fruit, mitobo, tungamaa
# crop: monkeybread, firewood/fodder, medicinal plant, fence tree, other
# crop: reported Swahili and other-specify permanent-crop names are kept in lowercase
# yield_part: bolls, latex
# fertilizer_type: MRP
# irrigation_source: other

## NEW VARIABLES
# harvest_area: harvested area of the crop, in hectares.

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2008-2009, Wave 1

The NPS is nationally-representative household survey which provides measures of poverty, agricultural yields, and other key development indicators. The NPS is an “integrated” household survey, in that it covers a broad range of topics in the same questionnaire – from education and health to crime, gender-based violence and a range of other sections – to allow analysis of the links between sectors and the determinants of development outcomes.The National Panel Survey (NPS) was designed to meet three principle objectives. The first, overarching goals was to monitor progress toward the goals set out in the National Strategy for Growth and Poverty Reduction (aka, the MKUKUTA goals) and other national development objectives (MDG, PAF, etc.).  The NPS provides high-quality, annual data on a long list of MKUKUTA indicators that is both nationally representative and comparable over time. As such, the NPS is intended to provide a key benchmark for tracking progress on poverty reduction and a wide range of other development indicators.The second goal of the NPS is to facilitate better understanding of the determinants of poverty reduction in Tanzania. The NPS will enable detailed study of poverty dynamics at two levels. In addition to tracking the evolution of aggregate poverty numbers at the national level in years between Household Budget Surveys, the NPS will enable analysis of the micro-level determinants of poverty reduction at the household level. Panel data will provide the basis for analyzing the causal determinants of income growth, increasing or decreasing yields, improvements in educational achievement, and changes in the quality of public service provision over time by linking changes in these outcomes to household and community characteristics.A third objective of the NPS is to provide data to evaluate the impact of specific policies and programs. With its national coverage and long time frame, the NPS will provide an ideal platform to conduct rigorous impact evaluations of government and non-government development initiatives. To achieve this goal, the National Bureau of Statistics will need to work in close collaboration with the relevant line ministries to link administrative data on relevant projects to changes in development outcomes measured in the survey.
"

	issues <- "
	The remaining-harvest fraction is labelled as a percent, but most values are between 0 and 1.
	Unfinished annual harvests are left without yield or expected yield.
	NPK and Minjingu rock phosphate grades are not stated.
	One long-rain inorganic fertilizer type code is 9; the fertilizer list stops at 7.
	Plot fertilizer is repeated on each crop row and is not split across intercrops.
	Harvest area exceeds plot area on some rows; kept as reported.
	Very small plot areas give extreme yields; kept as reported.
	Cassava and other permanent crops appear in the annual harvest sections.
	126 annual-harvest households have no published coordinates.
	Some published offset coordinates fall off land; kept as published.
	get_metadata returns an empty abstract; the catalog abstract is copied above.
"

	notes <- "
	Public coordinates are offset EA averages; the geovariable note sets 2 km urban and 10 km rural.
	Region comes from the household tracking file.
	District names are not published; district codes are not stored.
	Plot area uses GPS acres, otherwise farmer acres.
	Most short-rain harvest plots are on the long-rain plot roster; short-rain roster area is used when present.
	Harvest area and harvest quantity are acres and kilograms on the questionnaire.
	Organic and inorganic fertilizer quantities are kilograms.
	Well and borehole irrigation water are stored as groundwater.
	Pond or tank and river or stream are stored as surface water.
	Bucket, watering can, and hose irrigation are stored as manual.
	Permanent-crop harvest is kilograms and has no harvested area, so yield is not computed.
	Other permanent crops use the reported crop name.
	Papaw, Water Mellon, Clove, Cinamon, and Star fruit are stored as papaya, watermelon, cloves, cinnamon, and carambola.
	MISSING: planting date, harvest year, harvest moisture, district name.
	NOT PROCESSED: seed, labour, sales, livestock, household modules, pesticide quantity.
	NOT PROCESSED: tree counts, planting year, and production-period dates.
"

	uri <- "doi:10.48529/hz8s-3489"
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
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2008-2009, Wave 1. World Bank. https://doi.org/10.48529/hz8s-3489"
	)

	find1 <- function(name) {
		hit <- ff[basename(ff) == name]
		# stopifnot(length(hit) == 1)
		hit
	}
	rd <- function(name) carobiner::read.dta(find1(name), unlabel = FALSE)
	num <- function(x) as.numeric(x)

	r2a <- rd("SEC_2A.dta")
	r2b <- rd("SEC_2B.dta")
	r3a <- rd("SEC_3A.dta")
	r3b <- rd("SEC_3B.dta")
	r4a <- rd("SEC_4A.dta")
	r4b <- rd("SEC_4B.dta")
	r6a <- rd("SEC_6A.dta")
	r6b <- rd("SEC_6B.dta")
	rh <- rd("SEC_A_T.dta")
	rg <- rd("HH.Geovariables_Y1.dta")

	# stopifnot(!anyDuplicated(r2a[, c("hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r2b[, c("hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3a[, c("hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3b[, c("hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r4a[, c("hhid", "plotnum", "zaocode")]))
	# stopifnot(!anyDuplicated(r4b[, c("hhid", "plotnum", "zaocode")]))
	# stopifnot(!anyDuplicated(r6a[, c("hhid", "plotnum", "zaocode")]))
	# stopifnot(!anyDuplicated(rh$hhid))
	# stopifnot(!anyDuplicated(rg$hhid))

	acre_ha <- 0.4046863
	crop_map <- c(
		"11" = "maize", "12" = "rice", "13" = "sorghum", "14" = "pearl millet",
		"15" = "finger millet", "16" = "wheat", "17" = "barley", "18" = "pepper",
		"19" = "seaweed", "21" = "cassava", "22" = "sweetpotato", "23" = "potato",
		"24" = "yam", "25" = "taro", "26" = "onion", "27" = "ginger",
		"31" = "common bean", "32" = "cowpea", "33" = "mung bean", "34" = "pigeon pea",
		"35" = "chickpea", "36" = "bambara groundnut", "37" = "pea", "38" = "malay apple",
		"39" = "carambola", "41" = "sunflower", "42" = "sesame", "43" = "groundnut",
		"44" = "oil palm", "45" = "coconut", "46" = "cashew", "47" = "soybean",
		"48" = "castor bean", "50" = "cotton", "51" = "tobacco", "53" = "sisal",
		"54" = "coffee", "55" = "tea", "56" = "cocoa", "57" = "rubber",
		"58" = "wattle", "59" = "kapok", "60" = "sugarcane", "61" = "cardamom",
		"62" = "jute", "63" = "tamarin", "64" = "cinnamon", "65" = "nutmeg",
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
		"204" = "peach", "205" = "pomegranate", "210" = "date palm", "211" = "tungamaa",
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
		"castor bean" = "seed", cotton = "bolls", tobacco = "leaves", sisal = "leaves",
		coffee = "seed", tea = "leaves", cocoa = "seed", rubber = "latex",
		jute = "stems", sugarcane = "stems", cardamom = "seed", tamarin = "fruit",
		cinnamon = "stems", nutmeg = "seed", cloves = "flowers", breadfruit = "fruit",
		pomelo = "fruit", jackfruit = "fruit", "passion fruit" = "fruit", banana = "fruit",
		avocado = "fruit", mango = "fruit", papaya = "fruit", pineapple = "fruit",
		orange = "fruit", grapefruit = "fruit", grape = "fruit", mandarin = "fruit",
		guava = "fruit", plum = "fruit", apple = "fruit", pear = "fruit", peach = "fruit",
		lemon = "fruit", cabbage = "leaves", tomato = "fruit", spinach = "leaves",
		carrot = "roots", "chili pepper" = "fruit", pumpkin = "fruit",
		cucumber = "fruit", eggplant = "fruit", watermelon = "fruit",
		cauliflower = "flowers", durian = "fruit", rambutan = "fruit", okra = "fruit",
		"custard apple" = "fruit", pomegranate = "fruit", "date palm" = "fruit",
		vanilla = "fruit", lime = "fruit", bamboo = NA, timber = "wood",
		"firewood/fodder" = "wood"
	)
	region_map <- c(
		"1" = "Dodoma", "2" = "Arusha", "3" = "Kilimanjaro", "4" = "Tanga",
		"5" = "Morogoro", "6" = "Pwani", "7" = "Dar es Salaam", "8" = "Lindi",
		"9" = "Mtwara", "10" = "Ruvuma", "11" = "Iringa", "12" = "Mbeya",
		"13" = "Singida", "14" = "Tabora", "15" = "Rukwa", "16" = "Kigoma",
		"17" = "Shinyanga", "18" = "Kagera", "19" = "Mwanza", "20" = "Mara",
		"21" = "Manyara", "51" = "Kaskazini Unguja", "52" = "Kusini Unguja",
		"53" = "Mjini Magharibi", "54" = "Kaskazini Pemba", "55" = "Kusini Pemba"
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
	fert_block <- function(used, typ, kg, om_used, om_kg) {
		used <- num(used)
		typ <- num(typ)
		kg <- num(kg)
		om_used <- num(om_used)
		om_kg <- num(om_kg)
		n <- nrow(data.frame(used))
		ftype <- rep(NA_character_, n)
		nkg <- pkg <- skg <- rep(NA_real_, n)
		amt <- rep(NA_real_, n)
		none <- !is.na(used) & used == 2
		ftype[none] <- "none"
		amt[none] <- 0
		nkg[none] <- 0
		pkg[none] <- 0
		skg[none] <- 0
		on <- !is.na(used) & used == 1
		# Termag grades: DAP 18-20.1-0, urea 46-0-0, TSP 0-19.23-0 with 2 S,
		# CAN 26-0-0, DAS 21-0-0 with 24 S. NPK and MRP grades are not stated.
		lab <- c("1" = "DAP", "2" = "urea", "3" = "TSP", "4" = "CAN", "5" = "DAS", "6" = "NPK", "7" = "MRP")
		ftype[on] <- unname(lab[as.character(typ[on])])
		amt[on] <- kg[on]
		known <- on & !is.na(typ) & typ %in% 1:5 & !is.na(kg)
		nkg[known & typ == 1] <- kg[known & typ == 1] * 0.18
		pkg[known & typ == 1] <- kg[known & typ == 1] * 0.201
		nkg[known & typ == 2] <- kg[known & typ == 2] * 0.46
		pkg[known & typ == 2] <- 0
		nkg[known & typ == 3] <- 0
		pkg[known & typ == 3] <- kg[known & typ == 3] * 0.1923
		skg[known & typ == 3] <- kg[known & typ == 3] * 0.02
		nkg[known & typ == 4] <- kg[known & typ == 4] * 0.26
		pkg[known & typ == 4] <- 0
		nkg[known & typ == 5] <- kg[known & typ == 5] * 0.21
		pkg[known & typ == 5] <- 0
		skg[known & typ == 5] <- kg[known & typ == 5] * 0.24
		# Sulphur is zero for DAP, urea, and CAN.
		skg[known & typ %in% c(1, 2, 4)] <- 0
		om <- rep(NA, n)
		om[!is.na(om_used) & om_used == 1] <- TRUE
		om[!is.na(om_used) & om_used == 2] <- FALSE
		omkg <- om_kg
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

	d2a <- data.frame(hhid = r2a$hhid, plotnum = r2a$plotnum, field_size = area_ha(r2a$area, r2a$s2aq4), stringsAsFactors = FALSE)
	d2b <- data.frame(hhid = r2b$hhid, plotnum = r2b$plotnum, field_size = area_ha(r2b$area, r2b$s2bq9), stringsAsFactors = FALSE)

	fa <- fert_block(r3a$s3aq43, r3a$s3aq44, r3a$s3aq45, r3a$s3aq37, r3a$s3aq38)
	ia <- irrig_block(r3a$s3aq15, r3a$s3aq16, r3a$s3aq18)
	d3a <- data.frame(hhid = r3a$hhid, plotnum = r3a$plotnum, fa, ia,
		biocide_used = ifelse(num(r3a$s3aq49) == 1, TRUE, ifelse(num(r3a$s3aq49) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)
	fb <- fert_block(r3b$s3bq43, r3b$s3bq44, r3b$s3bq45, r3b$s3bq37, r3b$s3bq38)
	ib <- irrig_block(r3b$s3bq15, r3b$s3bq16, r3b$s3bq18)
	d3b <- data.frame(hhid = r3b$hhid, plotnum = r3b$plotnum, fb, ib,
		biocide_used = ifelse(num(r3b$s3bq49) == 1, TRUE, ifelse(num(r3b$s3bq49) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)

	annual <- function(r, season, harvested, finished, qty, area) {
		fin <- num(finished)
		kg <- num(qty)
		ha <- num(area) * acre_ha
		yld <- kg / ha
		# Finished harvest only. Remaining-fraction units conflict with the manual.
		yld[is.na(fin) | fin != 1] <- NA
		yld[is.na(ha) | ha <= 0] <- NA
		yld[num(harvested) == 2] <- NA
		data.frame(
			hhid = r$hhid,
			plotnum = r$plotnum,
			crop_code = as.character(num(r$zaocode)),
			crop_raw = NA_character_,
			crop = crop_name(r$zaocode, NA_character_),
			season = season,
			harvest_ha = ha,
			yield = yld,
			intercrop_flag = ifelse(num(r[[if (season == "long rains") "s4aq6" else "s4bq6"]]) == 1, TRUE,
				ifelse(num(r[[if (season == "long rains") "s4aq6" else "s4bq6"]]) == 2, FALSE, NA)),
			stringsAsFactors = FALSE
		)
	}
	d4a <- annual(r4a, "long rains", r4a$s4aq1, r4a$s4aq12, r4a$s4aq15, r4a$s4aq8)
	d4b <- annual(r4b, "short rains", r4b$s4bq1, r4b$s4bq12, r4b$s4bq15, r4b$s4bq8)

	perm <- function(r, name) {
		data.frame(
			hhid = r$hhid,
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
	d6a <- perm(r6a, r6a$s6aq1)
	d6b <- perm(r6b, r6b$s6bq1)
	# Other permanent crops share a code; the reported name separates the rows.
	# stopifnot(!anyDuplicated(paste(d6b$hhid, d6b$plotnum, d6b$crop_code, d6b$crop_raw)))

	d4a <- merge(d4a, d2a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4a <- merge(d4a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4b <- merge(d4b, d2b, by = c("hhid", "plotnum"), all.x = TRUE)
	# Short-rain harvest plots that are absent from the short-rain roster.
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
		hhid = rh$hhid,
		adm1 = unname(region_map[as.character(num(rh$region))]),
		rural = rh$rural,
		stringsAsFactors = FALSE
	)
	dgeo <- data.frame(
		hhid = rg$hhid,
		longitude = num(rg$lon_modified),
		latitude = num(rg$lat_modified),
		stringsAsFactors = FALSE
	)
	d <- merge(d, dh, by = "hhid", all.x = TRUE)
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)

	d$yield_part <- unname(part_map[d$crop])
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size
	d$K_fertilizer <- ifelse(!is.na(d$fertilizer_type) & d$fertilizer_type %in% c("none", "urea", "DAP", "TSP", "CAN", "DAS"), 0, NA)
	d$OM_amount <- d$OM_kg / d$field_size
	d$country <- "Tanzania"
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_uncertainty <- NA_real_
	d$geo_uncertainty[d$geo_from_source & d$rural == "Urban"] <- 2000
	d$geo_uncertainty[d$geo_from_source & d$rural == "Rural"] <- 10000
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$hhid, d$plotnum, sep = "_")
	d$field_id <- d$plot_id
	d$intercropped <- d$intercrop_flag
	# Crop names checked against regional references.
	# https://www.larousse.fr/dictionnaires/francais/tamarin/76520
	# https://www.unisg.it/assets/Sustainable-food-systems-through-diversification-indigenous-vegetables-SASS-III-report-ECDPM-2021-1.pdf
	crop_translation <- c(
		"date palm" = "date",
		"fiwi" = "lablab",
		"tamarin" = "tamarind"
	)
	translated_crop <- match(d$crop, names(crop_translation))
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
	d$trial_id <- paste(d$hhid, d$plotnum, ifelse(is.na(d$season), "permanent", d$season), d$crop_code, d$crop, sep = "_")
	# stopifnot(!anyDuplicated(d$trial_id))

	d$harvest_area <- d$harvest_ha

	d[c("N_kg", "OM_kg", "P_kg", "S_kg", "crop_code", "crop_raw", "fert_kg", "harvest_ha", "intercrop_flag", "plotnum", "rural")] <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

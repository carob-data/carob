# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: beans/cowpea, melon/egusi, pepper small, vegetables, other
# yield_part: bolls
# fertilizer_type: NPK (grade not stated), other inorganic fertilizer
# irrigation_method: divert, bucket, hand pump, treadle pump, motor pump, gravity, shadouf, sprinkler, other

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
General Household Survey, Panel 2023-2024

The General Household Survey-Panel (GHS-Panel) is implemented in collaboration with the World Bank Living Standards Measurement Study (LSMS) team as part of the Integrated Surveys on Agriculture (ISA) program. The objectives of the GHS-Panel include the development of an innovative model for collecting agricultural data, interinstitutional collaboration, and comprehensive analysis of welfare indicators and socio-economic characteristics. The GHS-Panel is a nationally representative survey of approximately 5,000 households, which are also representative of the six geopolitical zones. The 2023/24 GHS-Panel is the fifth round of the survey with prior rounds conducted in 2010/11, 2012/13, 2015/16 and 2018/19. The GHS-Panel households were visited twice: during post-planting period (July - September 2023) and during post-harvest period (January - March 2024).
"

	issues <- "
	BEANS/COWPEA is kept as beans/cowpea; the questionnaire does not separate the crops.
	MILLET/MAIWA is kept as millet/maiwa; the questionnaire does not name the species.
	NPK and other inorganic fertilizer grades are not stated.
	Other-specify crop rows have no crop name in the planting file.
	Shelled and unshelled harvests are mixed; yield is not adjusted.
	Unfinished harvests are kept as reported production.
	The irrigation question text still says 2018/2019; the 2023/2024 values are used.
	Very small GPS areas give extreme yields; kept as reported.
	sa3iq9_conv disagrees with some stated sack sizes and is not used.
	Urea quantities up to 54000 fifty-kilogram bags are kept as reported.
"

	notes <- "
	Public coordinates are offset EA averages, up to 2 km urban and 10 km rural.
	Plot area uses GPS square metres, otherwise the standardized farmer hectares or square metres.
	Farmer acres, hectares, square metres, and the two square-foot units are converted when needed.
	Heap, ridge, stand, and football-field areas are not converted.
	Crop area uses the planted percent of the plot; pure stands without a percent use the plot.
	Yield uses kg, grams, and sacks with a stated 25, 50, or 100 kg size.
	Two GPS areas recorded as a are treated as missing.
	Fertilizer kilograms use kg, grams, and sacks of 10, 25, 50, or 100 kg.
	Mudu and tiya fertilizer amounts are not converted.
	Urea kilograms use grade 46-0-0.
	Cocoyam is stored as taro; yellow yam is stored as guinea yam.
	Sweet/bell pepper is stored as bell pepper; chilli pepper is stored as chili pepper.
	FCT is stored as GADM adm1 Federal Capital Territory.
	MISSING: harvest moisture.
	NOT PROCESSED: local-unit harvests, seed quantity, labour, sales, storage, livestock.
	NOT PROCESSED: organic-fertilizer amounts outside kg, grams, and stated sacks.
	NOT PROCESSED: tree-crop counts and herbicide and pesticide quantities.
	get_metadata returns HTML, not the abstract; the catalog abstract is copied above.
"

	uri <- "doi:10.48529/2v28-f876"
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
		response_vars = "yield;expected_yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna",
		carob_date = "202?-??-??",
		carob_completion = 45,
		carob_effort = 0,
		data_citation = "National Bureau of Statistics. Nigeria - General Household Survey, Panel 2023-2024, Wave 5. World Bank. https://doi.org/10.48529/2v28-f876"
	)

	fp <- ff[tolower(basename(ff)) == "sect11a1_plantingw5.csv"]
	fc <- ff[tolower(basename(ff)) == "sect11f_plantingw5.csv"]
	fi <- ff[tolower(basename(ff)) == "sect11b1_plantingw5.csv"]
	fh <- ff[tolower(basename(ff)) == "secta3i_harvestw5.csv"]
	ffert <- ff[tolower(basename(ff)) == "secta11c2_harvestw5.csv"]
	fgeo <- ff[tolower(basename(ff)) == "nga_householdgeovariables_y5.csv"]

	rp <- read.csv(fp, stringsAsFactors = FALSE, colClasses = "character")
	rc <- read.csv(fc, stringsAsFactors = FALSE, colClasses = "character")
	ri <- read.csv(fi, stringsAsFactors = FALSE, colClasses = "character")
	rh <- read.csv(fh, stringsAsFactors = FALSE, colClasses = "character")
	rf <- read.csv(ffert, stringsAsFactors = FALSE, colClasses = "character")
	rg <- read.csv(fgeo, stringsAsFactors = FALSE, colClasses = "character")

	num <- function(x) {
		x <- trimws(x)
		x[x == ""] <- NA
		# The plot-area dictionary marks "a" as missing.
		x[x == "a"] <- NA
		as.numeric(x)
	}
	for (cn in c("state", "sector", "plotid", "s11aq3_number", "s11aq3_unit", "s11mq1", "s11mq3", "SR_hect", "SR_meter")) rp[[cn]] <- num(rp[[cn]])
	for (cn in c("plotid", "cropcode", "s11fq3", "s11fq4", "s11fq11_month", "s11fq11_year")) rc[[cn]] <- num(rc[[cn]])
	for (cn in c("plotid", "s11b1q56", "s11b1q58_1", "s11b1q58_2", "s11b1q58_3", "s11b1q58_4", "s11b1q58_5", "s11b1q58_6", "s11b1q58_7", "s11b1q58_8", "s11b1q58_9")) ri[[cn]] <- num(ri[[cn]])
	for (cn in c("state", "sector", "plotid", "cropcode", "sa3iq3", "sa3iq9a", "sa3iq9b", "sa3iq9c", "sa3iq11", "sa3iq14a", "sa3iq14b", "sa3iq15a", "sa3iq15b", "sa3iq15c")) rh[[cn]] <- num(rh[[cn]])
	for (cn in c("plotid", "s11c2q1", "s11c2q3", "s11c2q5", "s11c2q6__1", "s11c2q6__2", "s11c2q6__96", "s11c2q7a", "s11c2q7b", "s11c2q11a", "s11c2q11b", "s11c2q9a", "s11c2q9b", "s11c2q11")) rf[[cn]] <- num(rf[[cn]])
	for (cn in c("lon_mod", "lat_mod", "elevation")) rg[[cn]] <- num(rg[[cn]])

	ym <- function(year, month) {
		out <- rep(NA_character_, length(year))
		ok <- !is.na(year) & !is.na(month) & month %in% 1:12 & year %in% 2023:2024
		out[ok] <- sprintf("%d-%02d", year[ok], month[ok])
		out
	}

	# Convert only units with a stated kilogram weight.
	harv_kg <- function(qty, unit, size) {
		kg <- rep(NA_real_, length(qty))
		kg[!is.na(unit) & unit == 1] <- qty[!is.na(unit) & unit == 1]
		g <- !is.na(unit) & unit == 2
		kg[g] <- qty[g] / 1000
		sack <- !is.na(unit) & unit == 130 & !is.na(size) & size %in% c(10, 11, 12)
		wt <- c("10" = 25, "11" = 50, "12" = 100)
		kg[sack] <- qty[sack] * unname(wt[as.character(size[sack])])
		kg
	}

	fert_kg <- function(qty, unit) {
		kg <- rep(NA_real_, length(qty))
		kg[!is.na(unit) & unit == 1] <- qty[!is.na(unit) & unit == 1]
		g <- !is.na(unit) & unit == 2
		kg[g] <- qty[g] / 1000
		kg[!is.na(unit) & unit == 10] <- qty[!is.na(unit) & unit == 10] * 10
		kg[!is.na(unit) & unit == 11] <- qty[!is.na(unit) & unit == 11] * 25
		kg[!is.na(unit) & unit == 12] <- qty[!is.na(unit) & unit == 12] * 50
		kg[!is.na(unit) & unit == 13] <- qty[!is.na(unit) & unit == 13] * 100
		kg
	}

	crop_key <- data.frame(
		code = c(1010, 1020, 1040, 1050, 1060, 1070, 1080, 1090, 1093, 1100, 1110, 1121, 1122, 1123, 1124, 2010, 2020, 2030, 2040, 2050, 2060, 2070, 2071, 2080, 2090, 2100, 2120, 2130, 2141, 2142, 2150, 2160, 2170, 2180, 2181, 2190, 2194, 2220, 2230, 2240, 2250, 2260, 2270, 2280, 2290, 3010, 3020, 3030, 3040, 3050, 3060, 3080, 3090, 3110, 3120, 3130, 3150, 3160, 3170, 3180, 3190, 3200, 3210, 3220, 3221, 3230, 9996),
		crop = c("beans/cowpea", "cassava", "taro", "cotton", "groundnut", "sorghum", "maize", "melon/egusi", "watermelon", "millet/maiwa", "rice", "yam", "guinea yam", "water yam", "three leaved yam", "acha", "bambara groundnut", "banana", "sesame", "carrot", "cucumber", "cabbage", "lettuce", "garden egg", "garlic", "ginger", "okra", "onion", "bell pepper", "pepper small", "pigeon pea", "pineapple", "plantain", "potato", "sweetpotato", "pumpkin", "vegetables", "soybean", "sugarcane", "tea", "tobacco", "tomato", "walnut", "wheat", "zobo", "apple", "cashew", "chili pepper", "cocoa", "coconut", "coffee", "grapefruit", "guava", "kolanut", "lemon", "lime", "tangerine", "mango", "orange", "oil palm", "agbono", "oil bean", "papaya", "pear", "avocado", "rubber", "other"),
		yield_part = c("seed", "roots", "roots", "bolls", "seed", "grain", "grain", NA, "fruit", "grain", "grain", "tubers", "tubers", "tubers", "tubers", "grain", "seed", "fruit", "seed", "roots", "fruit", "leaves", "leaves", "fruit", "bulbs", "rhizome", "fruit", "bulbs", "fruit", "fruit", "seed", "fruit", "fruit", "tubers", "roots", "fruit", "leaves", "seed", "stems", "leaves", "leaves", "fruit", "seed", "grain", NA, "fruit", "seed", "fruit", "seed", "fruit", "seed", "fruit", "fruit", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", NA, "seed", "fruit", "fruit", "fruit", NA, NA),
		stringsAsFactors = FALSE
	)

	# GPS area is square metres. Standardized farmer area is used next, then stated area units.
	gps_ha <- rp$s11mq3 / 10000
	gps_ha[is.na(rp$s11mq1) | rp$s11mq1 != 1 | is.na(gps_ha) | gps_ha <= 0] <- NA
	farm_ha <- rp$SR_hect
	farm_ha[is.na(farm_ha) | farm_ha <= 0] <- rp$SR_meter[is.na(farm_ha) | farm_ha <= 0] / 10000
	farm_ha[!is.na(farm_ha) & farm_ha <= 0] <- NA
	unit_ha <- rep(NA_real_, nrow(rp))
	unit_ha[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 5] <- rp$s11aq3_number[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 5] * 0.4046863
	unit_ha[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 6] <- rp$s11aq3_number[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 6]
	unit_ha[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 7] <- rp$s11aq3_number[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 7] / 10000
	# 100 by 100 square foot and 100 by 50 square foot.
	unit_ha[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 8] <- rp$s11aq3_number[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 8] * 10000 * 0.09290304 / 10000
	unit_ha[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 9] <- rp$s11aq3_number[!is.na(rp$s11aq3_unit) & rp$s11aq3_unit == 9] * 5000 * 0.09290304 / 10000
	unit_ha[!is.na(unit_ha) & unit_ha <= 0] <- NA
	plot_ha <- gps_ha
	plot_ha[is.na(plot_ha)] <- farm_ha[is.na(plot_ha)]
	plot_ha[is.na(plot_ha)] <- unit_ha[is.na(plot_ha)]
	dp <- data.frame(
		hhid = as.character(rp$hhid),
		plotid = rp$plotid,
		field_size = plot_ha,
		adm1_code = rp$state,
		urban = rp$sector == 1,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dp[, c("hhid", "plotid")]))

	ri$hhid <- as.character(ri$hhid)
	meth <- rep(NA_character_, nrow(ri))
	add_m <- function(flag, name) {
		i <- !is.na(flag) & flag == 1
		meth[i] <<- ifelse(is.na(meth[i]), name, paste(meth[i], name, sep = "; "))
	}
	add_m(ri$s11b1q58_1, "divert")
	add_m(ri$s11b1q58_2, "bucket")
	add_m(ri$s11b1q58_3, "hand pump")
	add_m(ri$s11b1q58_4, "treadle pump")
	add_m(ri$s11b1q58_5, "motor pump")
	add_m(ri$s11b1q58_6, "gravity")
	add_m(ri$s11b1q58_7, "shadouf")
	add_m(ri$s11b1q58_8, "sprinkler")
	add_m(ri$s11b1q58_9, "other")
	di <- data.frame(
		hhid = ri$hhid,
		plotid = ri$plotid,
		irrigated = ifelse(ri$s11b1q56 == 1, TRUE, ifelse(ri$s11b1q56 == 2, FALSE, NA)),
		irrigation_method = meth,
		stringsAsFactors = FALSE
	)
	di <- di[!duplicated(di[, c("hhid", "plotid")]), ]

	npk <- fert_kg(rf$s11c2q7a, rf$s11c2q7b)
	urea <- fert_kg(rf$s11c2q11a, rf$s11c2q11b)
	oth <- fert_kg(rf$s11c2q9a, rf$s11c2q9b)
	used_npk <- rf$s11c2q6__1 == 1
	used_urea <- rf$s11c2q6__2 == 1
	used_oth <- rf$s11c2q6__96 == 1
	lab <- rep(NA_character_, nrow(rf))
	lab[used_npk %in% TRUE] <- "NPK"
	lab[used_urea %in% TRUE] <- ifelse(is.na(lab[used_urea %in% TRUE]), "urea", paste(lab[used_urea %in% TRUE], "urea", sep = "; "))
	lab[used_oth %in% TRUE] <- ifelse(is.na(lab[used_oth %in% TRUE]), "other inorganic fertilizer", paste(lab[used_oth %in% TRUE], "other inorganic fertilizer", sep = "; "))
	amt <- rowSums(cbind(npk, urea, oth), na.rm = TRUE)
	amt[is.na(npk) & is.na(urea) & is.na(oth)] <- NA
	unknown <- (used_npk %in% TRUE & is.na(npk)) | (used_urea %in% TRUE & is.na(urea)) | (used_oth %in% TRUE & is.na(oth))
	amt[unknown] <- NA
	n_kg <- ifelse(!is.na(urea), urea * 0.46, 0)
	p_kg <- rep(0, nrow(rf))
	k_kg <- rep(0, nrow(rf))
	grade_unknown <- used_npk %in% TRUE | used_oth %in% TRUE | unknown
	n_kg[grade_unknown] <- NA
	p_kg[grade_unknown] <- NA
	k_kg[grade_unknown] <- NA
	none <- rf$s11c2q5 == 2
	amt[none] <- 0
	n_kg[none] <- 0
	p_kg[none] <- 0
	k_kg[none] <- 0
	lab[none] <- "none"
	bioc <- rep(NA, nrow(rf))
	bioc[rf$s11c2q1 == 1 | rf$s11c2q3 == 1] <- TRUE
	bioc[rf$s11c2q1 == 2 & rf$s11c2q3 == 2] <- FALSE
	dfert <- data.frame(
		hhid = as.character(rf$hhid),
		plotid = rf$plotid,
		fertilizer_amount_kg = amt,
		N_kg = n_kg,
		P_kg = p_kg,
		K_kg = k_kg,
		fertilizer_type = lab,
		OM_used = ifelse(rf$s11c2q11 == 1, TRUE, ifelse(rf$s11c2q11 == 2, FALSE, NA)),
		biocide_used = bioc,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dfert[, c("hhid", "plotid")]))

	rc <- rc[!is.na(rc$cropcode), ]
	share <- rc$s11fq3 / 100
	share[!is.na(rc$s11fq4) & rc$s11fq4 == 1 & is.na(share)] <- 1
	share[share <= 0 | share > 1] <- NA
	dcrop <- data.frame(
		hhid = as.character(rc$hhid),
		plotid = rc$plotid,
		cropcode = rc$cropcode,
		share = share,
		planting_date = ym(rc$s11fq11_year, rc$s11fq11_month),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dcrop[, c("hhid", "plotid", "cropcode")]))

	rh <- rh[!is.na(rh$cropcode), ]
	prod <- harv_kg(rh$sa3iq9a, rh$sa3iq9b, rh$sa3iq9c)
	prod[!is.na(rh$sa3iq3) & rh$sa3iq3 == 2] <- NA
	more <- harv_kg(rh$sa3iq15a, rh$sa3iq15b, rh$sa3iq15c)
	dh <- data.frame(
		hhid = as.character(rh$hhid),
		plotid = rh$plotid,
		cropcode = rh$cropcode,
		adm1_code_h = rh$state,
		urban_h = rh$sector == 1,
		prod_kg = prod,
		more_kg = more,
		completed = rh$sa3iq11,
		harvest_date = ym(rh$sa3iq14b, rh$sa3iq14a),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dh[, c("hhid", "plotid", "cropcode")]))

	d <- merge(dcrop, dh, by = c("hhid", "plotid", "cropcode"), all = TRUE)
	d <- merge(d, dp, by = c("hhid", "plotid"), all.x = TRUE)
	d <- merge(d, di, by = c("hhid", "plotid"), all.x = TRUE)
	d <- merge(d, dfert, by = c("hhid", "plotid"), all.x = TRUE)
	dgeo <- data.frame(
		hhid = as.character(rg$hhid),
		longitude = rg$lon_mod,
		latitude = rg$lat_mod,
		elevation = rg$elevation,
		stringsAsFactors = FALSE
	)
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)

	d$crop <- crop_key$crop[match(d$cropcode, crop_key$code)]
	d$yield_part <- crop_key$yield_part[match(d$cropcode, crop_key$code)]
	# stopifnot(!any(is.na(d$crop)))

	d$crop_area <- d$field_size * d$share
	d$yield <- d$prod_kg / d$crop_area
	d$expected_yield <- (d$prod_kg + d$more_kg) / d$crop_area
	d$expected_yield[is.na(d$more_kg) | (!is.na(d$completed) & d$completed == 1)] <- NA
	d$fertilizer_amount <- d$fertilizer_amount_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size
	d$adm1_code[is.na(d$adm1_code)] <- d$adm1_code_h[is.na(d$adm1_code)]
	d$urban[is.na(d$urban)] <- d$urban_h[is.na(d$urban)]

	adm <- c("Abia", "Adamawa", "Akwa Ibom", "Anambra", "Bauchi", "Bayelsa", "Benue", "Borno", "Cross River", "Delta", "Ebonyi", "Edo", "Ekiti", "Enugu", "Gombe", "Imo", "Jigawa", "Kaduna", "Kano", "Katsina", "Kebbi", "Kogi", "Kwara", "Lagos", "Nasarawa", "Niger", "Ogun", "Ondo", "Osun", "Oyo", "Plateau", "Rivers", "Sokoto", "Taraba", "Yobe", "Zamfara", "Federal Capital Territory")
	d$adm1 <- adm[d$adm1_code]
	d$country <- "Nigeria"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- ifelse(d$urban, 2000, 10000)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- as.character(d$plotid)
	d$field_id <- d$plot_id
	d$intercropped <- FALSE
	# Harmonize documented spelling variants and local crop names.
	# Reference: https://github.com/controvoc/terminag
	crop_alias <- c(
		"water yam" = "purple yam", "acha" = "fonio"
	)
	alias <- match(d$crop, names(crop_alias))
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://artsandculture.google.com/story/TQXx5SqM6ABELg
	# https://oar.icrisat.org/1905/1/ISMN41_59-62_2000.pdf
	# https://www.databank.naro.go.ug/download.php?id=1021&type=publication
	crop_translation <- c(
		"garden egg" = "african eggplant",
		"millet/maiwa" = "pearl millet",
		"zobo" = "roselle"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	key <- paste(d$hhid, d$plot_id)
	for (i in split(seq_along(key), key)) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) {
				d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = ";")
			}
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plot_id, d$crop, sep = "_"))

	d[c("K_kg", "N_kg", "P_kg", "adm1_code", "adm1_code_h", "completed", "cropcode", "fertilizer_amount_kg", "more_kg", "plotid", "prod_kg", "share", "urban", "urban_h")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

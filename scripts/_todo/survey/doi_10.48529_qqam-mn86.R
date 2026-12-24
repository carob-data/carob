# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: oseille verte, forage cowpea, autres, pois sucré
# yield_part: bolls
# fertilizer_type: NPK (grade not stated), other chemical fertilizer

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
Enquête Agricole de Conjoncture Intégrée 2014

Les objectifs de l'EACI sont de :
- obtenir des données fondamentales du secteur rural;
- fournir des données détaillées sur les caractéristiques conjoncturelles des exploitations à des niveaux décentralisés;
- obtenir des renseignements détaillés sur les caractéristiques de la population agricole et sur les divers facteurs de production (type et quantité d'engrais, de pesticides, de semences, l'irrigation, le crédit, etc..);
- fournir des informations sur la participation des femmes à l'agriculture.
"

issues <- "
	Mil is mapped to pearl millet; the codebook says only Mil.
	Fonio is kept as fonio; the codebook does not name the species.
	NPK and other chemical fertilizer grades are not stated.
	Harvest kilogram-per-unit sometimes repeats the quantity or exceeds a bag weight.
	Other-crop free text 0 and non exploitee are kept as missing crop.
	Repeated harvest rows for the same plot and crop are kept.
	Conflicting passage-2 crop shares on one plot are left missing.
	Planting and harvest years are assigned from the 2014/15 campaign months.
	Unfinished harvests are kept as reported production.
	Very small GPS areas give extreme yields; kept as reported.
"

notes <- "
	Public agriculture files contain the heavy sample only.
	s3aq08c and s1cq13c are kg per local unit, not plot totals.
	Kilogram harvests use the reported quantity; other units use quantity times kg per unit.
	Plot area uses GPS hectares when the plot was measured, otherwise the farmer hectare estimate.
	Crop area uses the passage-2 share, otherwise the passage-1 share.
	Pure stands without a stated share use the whole parcel.
	Public coordinates are offset EA averages, up to 10 km in rural areas.
	Commune-center coordinates have no stated metre uncertainty.
	Tombouctou is stored as GADM adm1 Timbuktu.
	Urea and DAP kilograms use grades 46-0-0 and 18-20.1-0.
	irrigated is TRUE only for culture irriguée; flood and bas-fonds stay missing.
	Plots with duplicated fertilizer keys are left without fertilizer rates.
	Root crops use yield_part roots.
	Days that do not exist in the month are dropped; the year-month is kept.
	MISSING: harvest moisture.
	NOT PROCESSED: tree crops in section 3B, labour, sales, stocks, livestock, household modules.
	NOT PROCESSED: fertilizer and harvest amounts in sac and cart units.
	NOT PROCESSED: organic-fertilizer quantities.
"

	uri <- "doi:10.48529/qqam-mn86"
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
		carob_completion = 40,
		carob_effort = 0,
		data_citation = "Cellule de Planification et de Statistiques. Enquête Agricole de Conjoncture Intégrée 2014. World Bank. https://doi.org/10.48529/qqam-mn86"
	)

	fgeo <- ff[basename(ff) == "eaci_geovariables_2014.csv"]
	fp <- ff[basename(ff) == "eaciexploi_p1.csv"]
	fc <- ff[basename(ff) == "eaciculture_p1.csv"]
	fs <- ff[basename(ff) == "eacis1e_p2.csv"]
	fh <- ff[basename(ff) == "eacis3a_p2.csv"]
	ffert <- ff[basename(ff) == "eacis2c_p2.csv"]

	rgeo <- read.csv(fgeo, stringsAsFactors = FALSE)
	rp <- read.csv(fp, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rc <- read.csv(fc, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rs <- read.csv(fs, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rh <- read.csv(fh, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rf <- read.csv(ffert, stringsAsFactors = FALSE, fileEncoding = "latin1")

	# Kilogram rows already use kg. Other units store kg per unit in the equivalent column.
	to_kg <- function(qty, unit, per_unit) {
		kg <- rep(NA_real_, length(qty))
		is_kg <- !is.na(unit) & unit == 1 & !is.na(qty)
		kg[is_kg] <- qty[is_kg]
		conv <- !is.na(unit) & unit %in% 2:10 & !is.na(qty) & !is.na(per_unit) & per_unit > 0
		kg[conv] <- qty[conv] * per_unit[conv]
		kg
	}

	ym <- function(year, month, day) {
		out <- rep(NA_character_, length(year))
		ok <- !is.na(year) & !is.na(month) & month %in% 1:12
		last <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
		leap <- ok & month == 2 & ((year %% 4 == 0 & year %% 100 != 0) | year %% 400 == 0)
		maxday <- last[month]
		maxday[leap] <- 29
		has_day <- ok & !is.na(day) & day >= 1 & day <= maxday
		out[ok & !has_day] <- sprintf("%d-%02d", year[ok & !has_day], month[ok & !has_day])
		out[has_day] <- sprintf("%d-%02d-%02d", year[has_day], month[has_day], day[has_day])
		out
	}

	crop_key <- data.frame(
		code = c(101, 102, 103, 104, 105, 106, 107, 110, 111, 112, 113, 120, 121, 122, 123, 124, 130, 131, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 221, 222, 401, 402, 403, 601, 602, 603, 701, 702, 703, 901, 902, 903, 904, 905, 906, 907, 908, 909, 910, 911, 912),
		crop = c("pearl millet", "sorghum", "rice", "maize", "wheat", "barley", "fonio", "sweetpotato", "yam", "cassava", "taro", "cowpea", "groundnut", "bambara groundnut", "soybean", "sesame", "pois sucré", "ginger", "tomato", "onion", "shallot", "garlic", "chili pepper", "anis-cumens", "carrot", "okra", "lettuce", "potato", "eggplant", "cucumber", "watermelon", "melon", "courge", "oseille verte", "oseille rouge de Guinée", "cabbage", "mint", "beetroot", "green bean", "bell pepper", "cotton", "tobacco", "dah", "dolique", "forage cowpea", "bourgou", "sisal", "henné", "bottle gourd", "souchet", "girofle", "spinach", "celery", "parsley", "jaxatu", "radish", "turnip", "leek", "amaranth", "pea", "autres"),
		yield_part = c("grain", "grain", "grain", "grain", "grain", "grain", "grain", "roots", "tubers", "roots", "roots", "seed", "seed", "seed", "seed", "seed", "seed", "rhizome", "fruit", "bulbs", "bulbs", "bulbs", "fruit", NA, "roots", "fruit", "leaves", "tubers", "fruit", "fruit", "fruit", "fruit", "fruit", NA, NA, "leaves", "leaves", "roots", "pod", "fruit", "bolls", "leaves", NA, "seed", NA, NA, "leaves", NA, "fruit", NA, NA, "leaves", "leaves", "leaves", "fruit", "roots", "roots", "leaves", "leaves", "seed", NA),
		stringsAsFactors = FALSE
	)

	hh <- function(grappe, menage, extension) {
		paste(grappe, menage, extension, sep = "_")
	}

	dgeo <- data.frame(
		grappe = rgeo$grappe,
		longitude = rgeo$lon_dd_mod,
		latitude = rgeo$lat_dd_mod,
		elevation = rgeo$srtm_1k,
		geo_mod = rgeo$type,
		stringsAsFactors = FALSE
	)

	# GPS area is hectares. Unmeasured plots have filled GPS values, so use the measured flag.
	plot_ha <- rep(NA_real_, nrow(rp))
	measured <- !is.na(rp$s1bq06) & rp$s1bq06 == 1 & !is.na(rp$s1bq05a) & rp$s1bq05a > 0
	plot_ha[measured] <- rp$s1bq05a[measured]
	farmer <- is.na(plot_ha) & !is.na(rp$s1bq10) & rp$s1bq10 > 0
	plot_ha[farmer] <- rp$s1bq10[farmer]
	dp <- data.frame(
		hhid = hh(rp$grappe, rp$menage, rp$extension),
		block = rp$s1bq01,
		parcel = rp$s1bq02,
		field_size = plot_ha,
		adm1_code = rp$s0aq01,
		irrigated = ifelse(rp$s1bq36 == 5, TRUE, ifelse(rp$s1bq36 == 1, FALSE, NA)),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dp[, c("hhid", "block", "parcel")]))

	rf$hhid <- hh(rf$grappe, rf$menage, rf$extension)
	fert_key <- paste(rf$hhid, rf$s2cq01, rf$s2cq02)
	fert_dup <- fert_key %in% fert_key[duplicated(fert_key)]
	urea_kg <- ifelse(!is.na(rf$s2cq25b) & rf$s2cq25b == 1, rf$s2cq25a, NA)
	dap_kg <- ifelse(!is.na(rf$s2cq25d) & rf$s2cq25d == 1, rf$s2cq25c, NA)
	npk_kg <- ifelse(!is.na(rf$s2cq25f) & rf$s2cq25f == 1, rf$s2cq25e, NA)
	oth_kg <- ifelse(!is.na(rf$s2cq25h) & rf$s2cq25h == 1, rf$s2cq25g, NA)
	lab <- rep(NA_character_, nrow(rf))
	used_urea <- (!is.na(rf$s2cq25a) & rf$s2cq25a > 0) | (!is.na(urea_kg) & urea_kg > 0)
	used_dap <- (!is.na(rf$s2cq25c) & rf$s2cq25c > 0)
	used_npk <- (!is.na(rf$s2cq25e) & rf$s2cq25e > 0)
	used_oth <- (!is.na(rf$s2cq25g) & rf$s2cq25g > 0)
	lab[used_urea] <- "urea"
	lab[used_dap] <- ifelse(is.na(lab[used_dap]), "DAP", paste(lab[used_dap], "DAP", sep = "; "))
	lab[used_npk] <- ifelse(is.na(lab[used_npk]), "NPK", paste(lab[used_npk], "NPK", sep = "; "))
	lab[used_oth] <- ifelse(is.na(lab[used_oth]), "other chemical fertilizer", paste(lab[used_oth], "other chemical fertilizer", sep = "; "))
	amt <- rowSums(cbind(urea_kg, dap_kg, npk_kg, oth_kg), na.rm = TRUE)
	amt[is.na(urea_kg) & is.na(dap_kg) & is.na(npk_kg) & is.na(oth_kg)] <- NA
	# Unknown local units leave the kilogram total missing even if a product was named.
	unknown_unit <- (used_urea & is.na(urea_kg)) | (used_dap & is.na(dap_kg)) | (used_npk & is.na(npk_kg)) | (used_oth & is.na(oth_kg))
	amt[unknown_unit] <- NA
	n_kg <- ifelse(!is.na(urea_kg), urea_kg * 0.46, 0) + ifelse(!is.na(dap_kg), dap_kg * 0.18, 0)
	p_kg <- ifelse(!is.na(dap_kg), dap_kg * 0.201, 0)
	k_kg <- rep(0, nrow(rf))
	grade_unknown <- used_npk | used_oth | unknown_unit
	n_kg[grade_unknown] <- NA
	p_kg[grade_unknown] <- NA
	k_kg[grade_unknown] <- NA
	none <- !is.na(rf$s2cq21) & rf$s2cq21 == 2
	amt[none] <- 0
	n_kg[none] <- 0
	p_kg[none] <- 0
	k_kg[none] <- 0
	lab[none] <- "none"
	om <- rep(NA, nrow(rf))
	om[rf$s2cq04 == 1 | rf$s2cq09 == 1 | rf$s2cq15 == 1] <- TRUE
	om[rf$s2cq04 == 2 & rf$s2cq09 == 2 & rf$s2cq15 == 2] <- FALSE
	dfert <- data.frame(
		hhid = rf$hhid,
		block = rf$s2cq01,
		parcel = rf$s2cq02,
		fertilizer_amount_kg = amt,
		N_kg = n_kg,
		P_kg = p_kg,
		K_kg = k_kg,
		fertilizer_type = lab,
		OM_used = om,
		biocide_used = ifelse(rf$s2cq26 == 1, TRUE, ifelse(rf$s2cq26 == 2, FALSE, NA)),
		fert_dup = fert_dup,
		stringsAsFactors = FALSE
	)
	dfert$fertilizer_amount_kg[dfert$fert_dup] <- NA
	dfert$N_kg[dfert$fert_dup] <- NA
	dfert$P_kg[dfert$fert_dup] <- NA
	dfert$K_kg[dfert$fert_dup] <- NA
	dfert$fertilizer_type[dfert$fert_dup] <- NA
	dfert$OM_used[dfert$fert_dup] <- NA
	dfert$biocide_used[dfert$fert_dup] <- NA
	dfert <- dfert[!duplicated(dfert[, c("hhid", "block", "parcel")]), ]
	dfert$fert_dup <- NULL

	rc <- rc[!is.na(rc$s1cq03) & rc$s1cq03 != 999, ]
	share1 <- rc$s1cq06 / 100
	share1[!is.na(rc$s1cq05) & rc$s1cq05 == 1] <- 1
	share1[share1 <= 0 | share1 > 1] <- NA
	plant_month <- rc$s1cq11b
	plant_month[plant_month == 99] <- NA
	plant_day <- rc$s1cq11a
	plant_day[plant_day == 99] <- NA
	# Most planting is May-August 2014. January-April is taken as 2015.
	plant_year <- rep(2014L, nrow(rc))
	plant_year[!is.na(plant_month) & plant_month %in% 1:4] <- 2015L
	dcrop <- data.frame(
		hhid = hh(rc$grappe, rc$menage, rc$extension),
		grappe = rc$grappe,
		block = rc$s1cq01,
		parcel = rc$s1cq02,
		crop_code = rc$s1cq03,
		crop_other = rc$s1cq04,
		share1 = share1,
		planting_date = ym(plant_year, plant_month, plant_day),
		variety_type = c("local", "improved", "improved", "improved", "improved")[rc$s1cq09],
		pred_kg = to_kg(rc$s1cq13a, rc$s1cq13b, rc$s1cq13c),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dcrop[, c("hhid", "block", "parcel", "crop_code")]))

	rs <- rs[!is.na(rs$s1eq03b) & rs$s1eq03b != 999, ]
	rs <- rs[!duplicated(rs), ]
	share2 <- rs$s1eq08 / 100
	share2[!is.na(rs$s1eq07) & rs$s1eq07 == 1] <- 1
	share2[share2 <= 0 | share2 > 1] <- NA
	ds <- data.frame(
		hhid = hh(rs$grappe, rs$menage, rs$extension),
		block = rs$s1eq01,
		parcel = rs$s1eq02,
		crop_code = rs$s1eq03b,
		share2 = share2,
		stringsAsFactors = FALSE
	)
	share_key <- paste(ds$hhid, ds$block, ds$parcel, ds$crop_code)
	share_dup <- share_key %in% share_key[duplicated(share_key)]
	ds$share2[share_dup] <- NA
	ds <- ds[!duplicated(share_key), ]

	rh <- rh[!is.na(rh$s3aq03b) & rh$s3aq03b != 999, ]
	harv_month <- rh$s3aq07b
	harv_day <- rh$s3aq07a
	use_start <- is.na(harv_month) | harv_month == 99
	harv_month[use_start] <- rh$s3aq04b[use_start]
	harv_day[use_start] <- rh$s3aq04a[use_start]
	harv_month[harv_month == 99] <- NA
	harv_day[harv_day == 99] <- NA
	# Second visit ran December 2014 to February 2015. July-December is 2014.
	harv_year <- ifelse(!is.na(harv_month) & harv_month >= 7, 2014L, 2015L)
	dh <- data.frame(
		hhid = hh(rh$grappe, rh$menage, rh$extension),
		grappe = rh$grappe,
		block = rh$s3aq01,
		parcel = rh$s3aq02,
		crop_code = rh$s3aq03b,
		crop_other_h = rh$s3aq03a,
		prod_kg = to_kg(rh$s3aq08a, rh$s3aq08b, rh$s3aq08c),
		harvest_date = ym(harv_year, harv_month, harv_day),
		stringsAsFactors = FALSE
	)

	d <- merge(dcrop, dh, by = c("hhid", "grappe", "block", "parcel", "crop_code"), all = TRUE)
	d <- merge(d, ds, by = c("hhid", "block", "parcel", "crop_code"), all.x = TRUE)
	d <- merge(d, dp, by = c("hhid", "block", "parcel"), all.x = TRUE)
	d <- merge(d, dfert, by = c("hhid", "block", "parcel"), all.x = TRUE)
	d <- merge(d, dgeo, by = "grappe", all.x = TRUE)

	d$crop <- crop_key$crop[match(d$crop_code, crop_key$code)]
	d$yield_part <- crop_key$yield_part[match(d$crop_code, crop_key$code)]
	other <- d$crop_code == 912
	txt <- ifelse(!is.na(d$crop_other) & trimws(d$crop_other) != "", d$crop_other, d$crop_other_h)
	d$crop[other & !is.na(txt) & trimws(txt) != ""] <- tolower(trimws(txt[other & !is.na(txt) & trimws(txt) != ""]))
	# Free text 0 and non exploitee mark unused other-crop rows, not a crop name.
	unused <- other & (d$crop %in% c("0", "non expl", "non exploitee", "non explpoite", "autres"))
	d$crop[unused] <- NA
	d$yield_part[unused] <- NA

	d$share <- d$share2
	d$share[is.na(d$share)] <- d$share1[is.na(d$share)]
	d$crop_area <- d$field_size * d$share
	d$yield <- d$prod_kg / d$crop_area
	d$expected_yield <- d$pred_kg / d$crop_area
	d$fertilizer_amount <- d$fertilizer_amount_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size

	adm <- c("1" = "Kayes", "2" = "Koulikoro", "3" = "Sikasso", "4" = "Ségou", "5" = "Mopti", "6" = "Timbuktu", "7" = "Gao", "9" = "Bamako")
	d$adm1 <- unname(adm[as.character(d$adm1_code)])
	d$country <- "Mali"
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_uncertainty <- ifelse(!is.na(d$geo_mod) & d$geo_mod == "offset", 10000, NA)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$block, d$parcel, sep = "_")
	d$field_id <- d$plot_id
	d$intercropped <- FALSE
	# Crop names checked against regional references.
	# https://archivedsite.wahooas.org/web-ooas/sites/default/files/publications/2185/west-african-herbal-pharmacopoeiaok.pdf
	# https://help.fews.net/fde/v3/niger-country-book
	crop_translation <- c(
		"jaxatu" = "african eggplant",
		"dah" = "roselle"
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

	d[c("K_kg", "N_kg", "P_kg", "adm1_code", "block", "crop_code", "crop_other", "crop_other_h", "fertilizer_amount_kg", "geo_mod", "grappe", "parcel", "pred_kg", "prod_kg", "share", "share1", "share2")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

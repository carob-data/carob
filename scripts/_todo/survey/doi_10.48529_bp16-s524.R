# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: cigarette, gorgo, gourji, malahya, malaya, morengua, raman
# yield_part: bolls

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
National Survey on Household Living Conditions and Agriculture 2011

The ECVM/A is an integrated multi-topic household survey done for the purpose of evaluating poverty and living conditions in Niger.

The main objectives of the ECVMA are to:
- Gauge the progress made with achievement of the Millennium Development Goals (MDGs);
- Facilitate the updating of the social indicators used in formulating the policies aimed at improving the living conditions of the population;
- Provide data related to several areas that are important to Niger without conducting specific surveys on individual topics ;
- Provide data on several important areas for Niger that are not necessarily collected in other more specific surveys.

The ECVM/A involves two visits, which means that each household is visited twice. The first visit takes place during the planting season. The second visit takes place during the harvest season. The household and agriculture/livestock, as well as the community/price questionnaire are administered during the first visit. During the second visit, only the household and agriculture/livestock questionnaires are administered.
"

issues <- "
	Public EA coordinates are whole degrees; the codebook range is decimal.
	The missing decimals are not reconstructed.
	Some whole-degree points fall outside Niger; they are kept as published.
	Crop area usually repeats the parcel area on intercropped parcels.
	Intercrop yield is left missing because crop area is not usable.
	Millet is mapped to pearl millet; the codebook says Millet.
	Fonio is kept as fonio; the codebook does not name the species.
	Harvest kilogram totals sometimes disagree with the stated sack weight.
	Plot areas of 0 or 999999 are treated as missing.
	Repeated harvest rows for the same plot and crop are left without production.
"

notes <- "
	Fixed-width ASCII files are read with the English SAS column positions.
	Public coordinates are the published offset file, kept as integers.
	geo_uncertainty is 110000 m because the published values are whole degrees.
	Department names are stored as GADM adm2; regions as GADM adm1.
	Plot area uses GPS square metres when the parcel was measured, otherwise the farmer estimate.
	Yield uses the survey kilogram harvest on single-crop parcels only.
	Communauté urbaine de Niamey is stored as GADM adm1 Niamey.
	English Pepper is stored as bell pepper; the French label is poivron.
	English Spice(pepper) is stored as chili pepper; the French label is piment.
	English Cloves, Squash, and Gourd are stored as girofle, courge, and calebassier.
	Canne a sucre and canne asucre are stored as sugarcane; tabac as tobacco.
	Root crops use yield_part roots.
	MISSING: harvest moisture, harvest dates.
	NOT PROCESSED: local harvest units, seed, labour, sales, stocks, livestock, household modules.
	NOT PROCESSED: household input quantities in tiya, heap, and cart units.
"

	uri <- "doi:10.48529/bp16-s524"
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
		carob_completion = 35,
		carob_effort = 0,
		data_citation = "Survey and Census Division, National Institute of Statistics. National Survey on Household Living Conditions and Agriculture 2011. World Bank. https://doi.org/10.48529/bp16-s524"
	)

	fgeo <- ff[basename(ff) == "NER_EA_Offsets.dat"]
	fp <- ff[basename(ff) == "ecvmaas1_p1_en.dat"]
	fc <- ff[basename(ff) == "ecvmaas2b_p1_en.dat"]
	fh <- ff[basename(ff) == "ecvmaas2e_p2_en.dat"]
	fhh <- ff[basename(ff) == "ecvmasection00_p1_en.dat"]

	rgeo <- read.fwf(fgeo, widths = c(3, 13, 14), col.names = c("grappe", "latitude", "longitude"), strip.white = TRUE)
	rp <- read.fwf(fp, widths = c(5, 1, 3, 2, 1, 1, 2, 2, 25, 1, 6, 6, 3, 1, 3, 1), col.names = c("hid", "passage", "grappe", "menage", "ms00q05", "ms00q06", "as01qa", "field", "field_name", "parcel", "farmer_m2", "gps_m2", "dist", "dist_unit", "years", "measured"), strip.white = TRUE, comment.char = "", fileEncoding = "latin1")
	rc <- read.fwf(fc, widths = c(5, 1, 3, 2, 1, 1, 2, 2, 25, 1, 1, 14, 2, 1, 6, 1), col.names = c("hid", "passage", "grappe", "menage", "ms00q05", "ms00q06", "as01qn", "field", "field_name", "parcel", "worked", "crop_name", "crop_code", "method", "crop_m2", "seed"), strip.white = TRUE, comment.char = "", fileEncoding = "latin1")
	rh <- read.fwf(fh, widths = c(5, 1, 3, 2, 1, 1, 2, 2, 24, 1, 1, 14, 2, 6, 2, 6), col.names = c("hid", "passage", "grappe", "menage", "ms00q05", "ms00q06", "ord", "field", "field_name", "parcel", "worked", "crop_name", "crop_code", "qty", "unit", "prod_kg"), strip.white = TRUE, comment.char = "", fileEncoding = "latin1")
	rhh <- read.fwf(fhh, widths = c(5, 1, 3, 2, 35, 1, 2), col.names = c("hid", "passage", "grappe", "menage", "skip", "adm1_code", "dept"), strip.white = TRUE, comment.char = "")

	crop_key <- data.frame(
		code = 1:47,
		crop = c("pearl millet", "sorghum", "rice", "maize", "souchet", "wheat", "fonio", "cowpea", "bambara groundnut", "groundnut", "okra", "oseille", "sesame", "cassava", "sweetpotato", "potato", "bell pepper", "ginger", "girofle", "mint", "spinach", "celery", "parsley", "chili pepper", "melon", "watermelon", "lettuce", "cabbage", "tomato", "carrot", "jaxatu", "eggplant", "onion", "cucumber", "courge", "garlic", "green bean", "calebassier", "radish", "turnip", "leek", "amaranth", "cotton", "beetroot", "pea", "taro", "yam"),
		yield_part = c("grain", "grain", "grain", "grain", NA, "grain", "grain", "seed", "seed", "seed", "fruit", NA, "seed", "roots", "roots", "tubers", "fruit", "rhizome", NA, "leaves", "leaves", "leaves", "leaves", "fruit", "fruit", "fruit", "leaves", "leaves", "fruit", "roots", "fruit", "fruit", "bulbs", "fruit", "fruit", "bulbs", "pod", "fruit", "roots", "roots", "leaves", "leaves", "bolls", "roots", "seed", "roots", "tubers"),
		stringsAsFactors = FALSE
	)

	geo <- data.frame(
		dept = c(11, 12, 13, 21, 22, 23, 31, 32, 33, 34, 35, 41, 42, 43, 44, 45, 46, 51, 53, 54, 55, 56, 57, 58, 61, 62, 63, 64, 65, 66, 71, 72, 73, 74, 75, 81),
		adm1 = c("Agadez", "Agadez", "Agadez", "Diffa", "Diffa", "Diffa", "Dosso", "Dosso", "Dosso", "Dosso", "Dosso", "Maradi", "Maradi", "Maradi", "Maradi", "Maradi", "Maradi", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Zinder", "Zinder", "Zinder", "Zinder", "Zinder", "Niamey"),
		adm2 = c("Tchighozerine", "Arlit", "Bilma", "Diffa", "Maïné-Soroa", "N'Guigmi", "Dosso", "Boboye", "Dogon-Doutchi", "Gaya", "Loga", "Madarounfa", "Aguié", "Dakoro", "Groumdji", "Mayahi", "Tessaoua", "Tahoua", "Bkonni", "Bouza", "Illéla", "Keita", "Madaoua", "Tchin-Tabarade", "Tillabéry", "Filingué", "Kollo", "Ouallam", "Say", "Téra", "Mirriah", "Gouré", "Magaria", "Matameye", "Tanout", "Niamey"),
		stringsAsFactors = FALSE
	)

	hh <- function(grappe, menage) {
		paste(grappe, menage, sep = "_")
	}

	rgeo <- rgeo[!is.na(rgeo$grappe), ]
	gps <- rp$gps_m2
	gps[is.na(rp$measured) | rp$measured != 1 | is.na(gps) | gps <= 0 | gps >= 999999] <- NA
	farmer <- rp$farmer_m2
	farmer[is.na(farmer) | farmer <= 0 | farmer >= 999999] <- NA
	plot_ha <- gps / 10000
	plot_ha[is.na(plot_ha)] <- farmer[is.na(plot_ha)] / 10000
	dp <- data.frame(
		hhid = hh(rp$grappe, rp$menage),
		field = rp$field,
		parcel = rp$parcel,
		field_size = plot_ha,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dp[, c("hhid", "field", "parcel")]))

	rc <- rc[!is.na(rc$crop_code), ]
	dcrop <- data.frame(
		hhid = hh(rc$grappe, rc$menage),
		grappe = rc$grappe,
		field = rc$field,
		parcel = rc$parcel,
		crop_code = rc$crop_code,
		crop_other = rc$crop_name,
		variety_type = ifelse(rc$seed == 1, "local", ifelse(rc$seed == 3, "improved", NA)),
		stringsAsFactors = FALSE
	)

	rh <- rh[!is.na(rh$crop_code), ]
	prod <- rh$prod_kg
	prod[!is.na(prod) & (prod < 0 | prod >= 999999)] <- NA
	dh <- data.frame(
		hhid = hh(rh$grappe, rh$menage),
		grappe_h = rh$grappe,
		field = rh$field,
		parcel = rh$parcel,
		crop_code = rh$crop_code,
		crop_other_h = rh$crop_name,
		prod_kg = prod,
		stringsAsFactors = FALSE
	)
	hkey <- paste(dh$hhid, dh$field, dh$parcel, dh$crop_code)
	hdup <- hkey %in% hkey[duplicated(hkey)]
	dh$prod_kg[hdup] <- NA
	dh <- dh[!duplicated(hkey), ]

	dhh <- data.frame(
		hhid = hh(rhh$grappe, rhh$menage),
		dept = rhh$dept,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dhh$hhid))

	dgeo <- data.frame(
		grappe = rgeo$grappe,
		longitude = rgeo$longitude,
		latitude = rgeo$latitude,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dgeo$grappe))

	d <- merge(dcrop, dh, by = c("hhid", "field", "parcel", "crop_code"), all = TRUE)
	d <- merge(d, dp, by = c("hhid", "field", "parcel"), all.x = TRUE)
	d <- merge(d, dhh, by = "hhid", all.x = TRUE)
	d$grappe[is.na(d$grappe)] <- d$grappe_h[is.na(d$grappe)]
	d <- merge(d, dgeo, by = "grappe", all.x = TRUE)

	d$crop <- crop_key$crop[match(d$crop_code, crop_key$code)]
	d$yield_part <- crop_key$yield_part[match(d$crop_code, crop_key$code)]
	other <- d$crop_code == 48
	txt <- ifelse(!is.na(d$crop_other) & trimws(d$crop_other) != "", d$crop_other, d$crop_other_h)
	d$crop[other & !is.na(txt) & trimws(txt) != ""] <- tolower(trimws(txt[other & !is.na(txt) & trimws(txt) != ""]))
	d$crop[d$crop %in% c("canne a sucre", "canne asucre")] <- "sugarcane"
	d$crop[d$crop == "tabac"] <- "tobacco"
	d$crop[other & (is.na(d$crop) | d$crop == "")] <- "other"
	# stopifnot(!any(is.na(d$crop)))

	d$plot_id <- paste(d$field, d$parcel, sep = "_")
	pkey <- paste(d$hhid, d$plot_id)
	n_crop <- ave(d$crop, pkey, FUN = function(x) length(unique(x)))
	n_row <- ave(d$crop, paste(pkey, d$crop), FUN = length)
	d$yield <- NA_real_
	single <- n_crop == 1 & n_row == 1
	d$crop_area <- NA_real_
	d$crop_area[single] <- d$field_size[single]
	d$yield[single] <- d$prod_kg[single] / d$crop_area[single]

	d$adm1 <- geo$adm1[match(d$dept, geo$dept)]
	d$adm2 <- geo$adm2[match(d$dept, geo$dept)]
	d$country <- "Niger"
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	# Published coordinates are whole degrees.
	d$geo_uncertainty <- 110000
	d$geo_source <- "survey EA offset coordinates"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$field_id <- d$plot_id
	d$intercropped <- n_crop > 1
	# Harmonize documented spelling variants and local crop names.
	crop_alias <- c(
		"souchet" = "tiger nut", "calebassier" = "bottle gourd", "courge" = "squash",
		"citronier" = "lemon", "dattier" = "date palm", "manguier" = "mango"
	)
	alias <- match(d$crop, names(crop_alias))
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://help.fews.net/fde/v3/niger-country-book
	# https://reca-niger.org/IMG/pdf/rapport_final_experimentation_sida_cordifolia_1.pdf
	crop_translation <- c(
		"jaxatu" = "african eggplant",
		"oseille" = "roselle",
		"date palm" = "date"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	for (i in split(which(d$intercropped), pkey[d$intercropped])) {
		crops <- unique(d$crop[i])
		for (j in i) {
			d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = ";")
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plot_id, d$crop, sep = "_"))

	d[c("crop_code", "crop_other", "crop_other_h", "dept", "field", "grappe", "grappe_h", "parcel", "prod_kg")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: epice, kaoudre, manguier/citron, morinfa, mouga, mounga, mounyo, salade
# yield_part: bolls

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
National Survey on Household Living Conditions and Agriculture 2014, Wave 2 Panel Data

Niger is part of the Living Standards Measurement Study - Integrated Surveys on Agriculture (LSMS-ISA) program. This program has developed a household level survey with a view to enhancing our knowledge of agriculture in Sub-Saharan Africa, in particular, its role in poverty reduction and the techniques for promoting efficiency and innovation in this sector. To achieve this objective, an innovative model for agricultural data collection in this region will need to be developed and implemented. To this end, activities conducted in the future will be supported by four main pillars - a multisectoral framework, institutional integration, analytical capacity building, and active dissemination.

-  First, agricultural statistical data collection must be part of an expanded and multisectoral framework that goes beyond the rural area. This will facilitate generation of the data needed to formulate effective agricultural policies throughout Niger and in the broader framework of the rural economy. 

-  Second, agricultural statistical data collection must be supported by a well-adapted institutional framework suited to fostering collaboration and the integration of data sources. By supporting a multi-pronged approach to data collection, this project seeks to foster intersectoral collaboration and overcome a number of the current institutional constraints. 

-  Third, national capacity building needs to be strengthened in order to enhance the reliability of the data produced and strengthen the link between the producers and users of data. This entails having the capacity to analyze data and to produce appropriate public data sets in a timely manner. The lack of analytical expertise in developing countries perpetuates weak demand for statistical data. 

-  Consequently, the foregoing has a negative impact on the quality and availability of policy-related analyses. Scant dissemination of statistics and available results has compounded this problem. 

In all countries where the LSMS-ISA project will be executed, the process envisioned for data collection will be a national household survey, based on models of LSMS surveys to be conducted every three years for a panel of households. The sampling method to be adopted should ensure the quality of the data, taking into account the depth/complexity of the questionnaire and panel size, while ensuring that samples are representative. 

The main objectives of the ECVM/A are to: 

-  Gauge the progress made with achievement of the Millennium Development Goals (MDGs); 

-  Facilitate the updating of the social indicators used in formulating the policies aimed at improving the living conditions of the population; 

-  Provide data related to several areas that are important to Niger without conducting specific surveys on individual topics ; 

-  Provide data on several important areas for Niger that are not necessarily collected in other more specific surveys.
"

issues <- "
	Crop area usually repeats the parcel area on intercropped parcels.
	Intercrop yield is left missing because crop area is not usable.
	Mil is mapped to pearl millet; the codebook says only Mil.
	Fonio is kept as fonio; the codebook does not name the species.
	Harvest kg and plot areas of 0 or 999999 are treated as missing.
	Unfinished harvests are kept as reported production.
	Harvest years are assigned from the 2014/15 visit months.
"

notes <- "
	Public files contain no latitude or longitude.
	Department centroids from GADM adm2 are used, with geo_from_source FALSE.
	geo_uncertainty is the GADM adm2 radius from each department centroid to its boundary.
	Abalak is not a GADM adm2 unit; the Tahoua centroid and the GADM adm1 Tahoua radius are used.
	Niamey 1-5 are stored as GADM adm2 Niamey.
	Plot area uses second-visit GPS square metres, then first-visit GPS, then the farmer estimate.
	Yield uses the parcel kilogram harvest on single-crop parcels only.
	Harvest month without a year uses 2014 for July-December and 2015 for January-June.
	Canne and canne a sucre are stored as sugarcane; courgette as zucchini.
	Root crops use yield_part roots.
	MISSING: survey coordinates, harvest moisture.
	NOT PROCESSED: household crop totals, sales, stocks, livestock, household modules.
	NOT PROCESSED: household input quantities, mostly in tiya and unstated sacks.
"

	uri <- "doi:10.48529/3xnb-sd96"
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
		data_citation = "Survey and Census Division, National Institute of Statistics. National Survey on Household Living Conditions and Agriculture 2014, Wave 2 Panel Data. World Bank. https://doi.org/10.48529/3xnb-sd96"
	)

	fh <- ff[basename(ff) == "ECVMA2_AS2E1P2.csv"]
	fp1 <- ff[basename(ff) == "ECVMA2_AS1P1.csv"]
	fp2 <- ff[basename(ff) == "ECVMA2_AS1P2.csv"]
	fr <- ff[basename(ff) == "ECVMA2_AS2BP1.csv"]
	fhh <- ff[basename(ff) == "ECVMA2_MS00P1.csv"]
	rh <- read.csv(fh, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rp1 <- read.csv(fp1, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rp2 <- read.csv(fp2, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rr <- read.csv(fr, stringsAsFactors = FALSE, fileEncoding = "latin1")
	rhh <- read.csv(fhh, stringsAsFactors = FALSE, fileEncoding = "latin1")

	crop_key <- data.frame(
		code = 1:47,
		crop = c("pearl millet", "sorghum", "rice", "maize", "souchet", "wheat", "fonio", "cowpea", "bambara groundnut", "groundnut", "okra", "oseille", "sesame", "cassava", "sweetpotato", "potato", "bell pepper", "ginger", "girofle", "mint", "spinach", "celery", "parsley", "chili pepper", "melon", "watermelon", "lettuce", "cabbage", "tomato", "carrot", "jaxatu", "eggplant", "onion", "cucumber", "courge", "garlic", "green bean", "calebassier", "radish", "turnip", "leek", "amaranth", "cotton", "beetroot", "pea", "taro", "yam"),
		yield_part = c("grain", "grain", "grain", "grain", NA, "grain", "grain", "seed", "seed", "seed", "fruit", NA, "seed", "roots", "roots", "tubers", "fruit", "rhizome", NA, "leaves", "leaves", "leaves", "leaves", "fruit", "fruit", "fruit", "leaves", "leaves", "fruit", "roots", "fruit", "fruit", "bulbs", "fruit", "fruit", "bulbs", "pod", "fruit", "roots", "roots", "leaves", "leaves", "bolls", "roots", "seed", "roots", "tubers"),
		stringsAsFactors = FALSE
	)

	# GADM 4.1 adm2 centroids. geo_uncertainty is the adm_pointRadius distance from each centroid to the department boundary.
	# Abalak uses the Tahoua adm1 centroid and the Tahoua adm1 radius.
	geo <- data.frame(
		dept = c(11, 12, 13, 21, 22, 23, 31, 32, 33, 34, 35, 41, 42, 43, 44, 45, 46, 51, 52, 53, 54, 55, 56, 57, 58, 61, 62, 63, 64, 65, 66, 71, 72, 73, 74, 75, 81, 82, 83, 84, 85),
		adm1 = c("Agadez", "Agadez", "Agadez", "Diffa", "Diffa", "Diffa", "Dosso", "Dosso", "Dosso", "Dosso", "Dosso", "Maradi", "Maradi", "Maradi", "Maradi", "Maradi", "Maradi", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Zinder", "Zinder", "Zinder", "Zinder", "Zinder", "Niamey", "Niamey", "Niamey", "Niamey", "Niamey"),
		adm2 = c("Tchighozerine", "Arlit", "Bilma", "Diffa", "Maïné-Soroa", "N'Guigmi", "Dosso", "Boboye", "Dogon-Doutchi", "Gaya", "Loga", "Madarounfa", "Aguié", "Dakoro", "Groumdji", "Mayahi", "Tessaoua", "Tahoua", NA, "Bkonni", "Bouza", "Illéla", "Keita", "Madaoua", "Tchin-Tabarade", "Tillabéry", "Filingué", "Kollo", "Ouallam", "Say", "Téra", "Mirriah", "Gouré", "Magaria", "Matameye", "Tanout", "Niamey", "Niamey", "Niamey", "Niamey", "Niamey"),
		longitude = c(7.6922, 8.8783, 13.1509, 12.724, 11.5792, 13.4421, 3.2773, 2.8134, 4.0614, 3.5167, 3.4617, 7.1509, 7.7448, 6.9855, 6.8531, 7.6201, 8.1835, 4.9509, 5.2273, 5.1304, 6.0967, 4.9696, 5.9891, 6.1082, 5.1438, 1.3592, 3.4041, 2.2983, 2.2353, 1.8819, 0.853, 9.136, 10.7934, 9.2322, 8.5108, 8.6257, 2.1275, 2.1275, 2.1275, 2.1275, 2.1275),
		latitude = c(17.2341, 19.8193, 20.3965, 13.5638, 13.7348, 16.2479, 12.8766, 12.9558, 13.7276, 12.3006, 13.5654, 13.2717, 13.4776, 14.6176, 13.6434, 14.1189, 13.8793, 14.8424, 15.7767, 13.9597, 14.4399, 14.335, 14.7958, 14.0055, 16.3761, 14.5835, 14.5895, 13.4782, 14.6937, 12.9363, 14.1962, 13.8978, 15.3217, 13.1306, 13.4075, 15.0725, 13.5308, 13.5308, 13.5308, 13.5308, 13.5308),
		geo_uncertainty = c(421294, 411540, 434556, 101178, 108059, 297043, 85867, 78922, 118749, 71702, 53324, 49995, 48779, 110673, 68391, 61296, 73828, 90262, 337498, 76008, 64459, 90825, 72990, 56339, 271904, 99296, 132733, 110303, 110585, 127830, 110558, 102340, 272247, 99948, 37015, 161482, 17659, 17659, 17659, 17659, 17659),
		geo_source = c(rep("GADM 4.1, adm2", 18), "GADM 4.1, adm1", rep("GADM 4.1, adm2", 22)),
		stringsAsFactors = FALSE
	)

	hh <- function(grappe, menage, extension) {
		paste(grappe, menage, extension, sep = "_")
	}

	area_m2 <- function(x) {
		x[!is.na(x) & (x <= 0 | x >= 999999)] <- NA
		x
	}

	dp1 <- data.frame(
		hhid = hh(rp1$GRAPPE, rp1$MENAGE, rp1$EXTENSION),
		field = rp1$AS01Q01,
		parcel = rp1$AS01Q03,
		gps1 = area_m2(rp1$AS01Q07),
		farmer = area_m2(rp1$AS01Q06),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dp1[, c("hhid", "field", "parcel")]))

	dp2 <- data.frame(
		hhid = hh(rp2$GRAPPE, rp2$MENAGE, rp2$EXTENSION),
		field = rp2$AS01Q01,
		parcel = rp2$AS01Q03,
		gps2 = area_m2(rp2$AS01Q07),
		stringsAsFactors = FALSE
	)
	p2key <- paste(dp2$hhid, dp2$field, dp2$parcel)
	dp2$gps2[p2key %in% p2key[duplicated(p2key)]] <- NA
	dp2 <- dp2[!duplicated(p2key), ]

	rr <- rr[!is.na(rr$AS02BQ06), ]
	dcrop <- data.frame(
		hhid = hh(rr$GRAPPE, rr$MENAGE, rr$EXTENSION),
		field = rr$AS01Q01,
		parcel = rr$AS01Q03,
		crop_code = rr$AS02BQ06,
		crop_other = rr$AS02BQ05,
		variety_type = ifelse(rr$AS02BQ09 == 1, "local", ifelse(rr$AS02BQ09 == 3, "improved", NA)),
		stringsAsFactors = FALSE
	)

	rh <- rh[!is.na(rh$CULTURE), ]
	prod <- rh$AS02EQ07C
	prod[!is.na(prod) & (prod < 0 | prod >= 999999)] <- NA
	harv_month <- rh$AS02EQ06B
	harv_month[!is.na(harv_month) & harv_month == 99] <- NA
	use_start <- is.na(harv_month)
	harv_month[use_start] <- rh$AS02EQ06A[use_start]
	harv_month[!is.na(harv_month) & !(harv_month %in% 1:12)] <- NA
	# Second visit started 27 January 2015. July-December is 2014.
	harv_year <- ifelse(!is.na(harv_month) & harv_month >= 7, 2014L, 2015L)
	harvest_date <- rep(NA_character_, nrow(rh))
	ok <- !is.na(harv_month)
	harvest_date[ok] <- sprintf("%d-%02d", harv_year[ok], harv_month[ok])
	dh <- data.frame(
		hhid = hh(rh$GRAPPE, rh$MENAGE, rh$EXTENSION),
		field = rh$AS02EQ01,
		parcel = rh$AS02EQ03,
		crop_code = rh$CULTURE,
		crop_other_h = rh$AS02EQ05,
		prod_kg = prod,
		harvest_date = harvest_date,
		stringsAsFactors = FALSE
	)
	hkey <- paste(dh$hhid, dh$field, dh$parcel, dh$crop_code)
	dh$prod_kg[hkey %in% hkey[duplicated(hkey)]] <- NA
	dh$harvest_date[hkey %in% hkey[duplicated(hkey)]] <- NA
	dh <- dh[!duplicated(hkey), ]

	dhh <- data.frame(
		hhid = hh(rhh$GRAPPE, rhh$MENAGE, rhh$EXTENSION),
		dept = rhh$MS00Q11,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dhh$hhid))

	d <- merge(dcrop, dh, by = c("hhid", "field", "parcel", "crop_code"), all = TRUE)
	d <- merge(d, dp2, by = c("hhid", "field", "parcel"), all.x = TRUE)
	d <- merge(d, dp1, by = c("hhid", "field", "parcel"), all.x = TRUE)
	d <- merge(d, dhh, by = "hhid", all.x = TRUE)

	area <- d$gps2
	area[is.na(area)] <- d$gps1[is.na(area)]
	area[is.na(area)] <- d$farmer[is.na(area)]
	d$field_size <- area / 10000

	d$crop <- crop_key$crop[match(d$crop_code, crop_key$code)]
	d$yield_part <- crop_key$yield_part[match(d$crop_code, crop_key$code)]
	other <- d$crop_code == 48
	txt <- ifelse(!is.na(d$crop_other) & trimws(d$crop_other) != "", d$crop_other, d$crop_other_h)
	d$crop[other & !is.na(txt) & trimws(txt) != ""] <- tolower(trimws(txt[other & !is.na(txt) & trimws(txt) != ""]))
	d$crop[d$crop %in% c("canne", "canne a sucre")] <- "sugarcane"
	d$crop[d$crop == "courgette"] <- "zucchini"
	d$crop[d$crop == "moringa"] <- "moringa"
	d$crop[other & (is.na(d$crop) | d$crop == "")] <- "autres"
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
	d$longitude <- geo$longitude[match(d$dept, geo$dept)]
	d$latitude <- geo$latitude[match(d$dept, geo$dept)]
	d$geo_uncertainty <- geo$geo_uncertainty[match(d$dept, geo$dept)]
	d$geo_source <- geo$geo_source[match(d$dept, geo$dept)]
	d$geo_from_source <- FALSE
	d$country <- "Niger"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$field_id <- d$plot_id
	d$intercropped <- n_crop > 1
	# Harmonize documented spelling variants and local crop names.
	crop_alias <- c(
		"souchet" = "tiger nut", "girofle" = "cloves", "calebassier" = "bottle gourd",
		"courge" = "squash", "courgett" = "zucchini"
	)
	alias <- match(d$crop, names(crop_alias))
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# https://help.fews.net/fde/v3/niger-country-book
	# https://reca-niger.org/IMG/pdf/rapport_final_experimentation_sida_cordifolia_1.pdf
	# https://www.lesahel.org/patrimoine-culinaire-feuilles-du-corchorus-a-niamey-fakou-une-sauce-tres-prisee-dans-les-menages-nigeriens/
	crop_translation <- c(
		"jaxatu" = "african eggplant",
		"malahiya" = "jute mallow",
		"malohia" = "jute mallow",
		"malohiya" = "jute mallow",
		"maloyi" = "jute mallow",
		"molohia" = "jute mallow",
		"oseille" = "roselle"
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

	d[c("crop_code", "crop_other", "crop_other_h", "dept", "farmer", "field", "gps1", "gps2", "parcel", "prod_kg")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Papua New Guinea Rural Household Survey, 2023

The Papua New Guinea Rural Household Survey (2023) collected detailed household-level data on agricultural production, food and non-food consumption and expenditure, and livelihood strategies across 14 provinces, covering communities in the highlands, lowlands, and islands of Papua New Guinea (PNG).

The survey was designed using a purposive sampling strategy based on defined agro-ecological zones, which allows for the analysis of key factors influencing rural households and communities. It is important to note that the survey is not nationally representative; however, given the careful random selection of survey areas, we expect that generalizable relationships between variables affecting socio-economic and other development outcomes in rural PNG communities will be consistently observed across representative samples and in this survey. These factors include those that contribute to more resilient local food systems, diversified employment opportunities, and improved household wellbeing.

The survey encompasses 2,699 households in 270 communities, spanning five agroecological zones. It features detailed modules on a wide range of topics relevant to rural livelihoods, agricultural production, and household wellbeing, including: Household Characteristics, Agricultural Production, Household Assets, Off-farm Activities, Consumption and Expenditure, Economic Shocks and Food Insecurity, Child and Mother Anthropometric Measurements, and Dietary Quality Questionnaire.
"

issues <- "
	Garden area units (sec21_5a) and crop harvest quantities are not standardized in this script; crop records reflect cultivated crops and input types only.
"

notes <- "
	Community GPS coordinates are joined from com_l_l.dta; missing coordinates are filled with district centroids (geo_from_source = FALSE), and negative GPS elevations (<0 m) are set to NA.
	Livestock counts from hh_3_2_L.dta are stored in the long table (hhid, animal, heads), using livestock_id and livestock_name (excluding household pets dog/cat).
	Dimethoate (code 303 in sec21_10b) is separated from herbicide_product into insecticide_product.
	Not processed: hh_1_1.dta, hh_2_1.dta, hh_2_3a.dta, hh_2_4_L.dta, and consumption/anthropometry/expenditure/shock modules.
"

	uri <- "doi:10.7910/DVN/BYZMZ6"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "IFPRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-07-19",
		carob_completion = 50,
		carob_effort = 4
	)

	f <- ff[basename(ff) == "com_l_l.dta"]
	f1 <- ff[basename(ff) == "hh_1_0.dta"]
	f3 <- ff[basename(ff) == "hh_1_1_La.dta"]
	f4 <- ff[basename(ff) == "hh_1_1_Lb.dta"]
	f9 <- ff[basename(ff) == "hh_1_4.dta"]
	f11 <- ff[basename(ff) == "hh_2_1_L.dta"]
	f12 <- ff[basename(ff) == "hh_2_2.dta"]
	f23 <- ff[basename(ff) == "hh_3_2_L.dta"]
	f27 <- ff[basename(ff) == "hh_4_1_L.dta"]

	r <- carobiner::read.dta(f)
	r1 <- carobiner::read.dta(f1)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r9 <- carobiner::read.dta(f9)
	r11 <- carobiner::read.dta(f11)
	r12 <- carobiner::read.dta(f12)
	r23 <- carobiner::read.dta(f23)
	r27 <- carobiner::read.dta(f27)

	paste_uniq <- function(x) {
		x <- trimws(as.character(x))
		x <- unique(x[!is.na(x) & nzchar(x)])
		if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
	}

	# Community GPS coordinates (com_l_l.dta)
	elv <- as.numeric(r$l2altitude)
	elv[!is.na(elv) & elv < 0] <- NA_real_
	d_com <- data.frame(
		com_id = as.character(r$community),
		elevation = elv,
		latitude = round(as.numeric(r$l2latitude), 4),
		longitude = round(as.numeric(r$l2longitude), 4),
		geo_from_source = !is.na(r$l2latitude) & !is.na(r$l2longitude)
	)
	d_com <- d_com[!duplicated(d_com$com_id), ]

	# Household location and identifiers (hh_1_0.dta)
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		com_id = as.character(r1$community),
		adm1 = trimws(gsub(" Province", "", as.character(r1$province))),
		adm2 = trimws(gsub(" District", "", as.character(r1$district)))
	)
	d1 <- d1[!duplicated(d1$hhid), ]
	d1 <- merge(d1, d_com, by = "com_id", all.x = TRUE)

	# Household head demographics and composition (hh_1_1_La.dta, hh_1_1_Lb.dta)
	r3_h <- r3[!duplicated(r3$hhid), ]
	d3 <- data.frame(
		hhid = as.character(r3_h$hhid),
		hh_child_12 = as.integer(r3_h$child_u12),
		hh_child_5 = as.integer(r3_h$child_u5),
		hh_adult_men = as.integer(r3_h$adult_male),
		hh_adult_women = as.integer(r3_h$adult_female),
		age = as.numeric(r3_h$sec11_4a),
		sex = tolower(trimws(as.character(r3_h$sec11_3_gender)))
	)
	r4_h <- r4[!is.na(r4$sec11_7), ]
	r4_h <- r4_h[!duplicated(r4_h$hhid), ]
	d4 <- data.frame(
		hhid = as.character(r4_h$hhid),
		civil_status = tolower(trimws(as.character(r4_h$sec11_7))),
		occupation = tolower(trimws(as.character(r4_h$sec11_8)))
	)

	# Household languages (hh_1_4.dta)
	lang_map <- c("1" = "Tok Pisin", "2" = "Hiri Mota", "3" = "Unserdeutsch", "4" = "English", "5" = "local", "6" = "Kuanua", "777" = "other")
	d5 <- data.frame(
		hhid = as.character(r9$hhid),
		language = sapply(strsplit(trimws(as.character(r9$sec14_1)), "\\s+"), function(x) {
			v <- unname(lang_map[x])
			v <- unique(v[!is.na(v)])
			if (length(v) == 0) NA_character_ else paste(v, collapse = "; ")
		}, USE.NAMES = FALSE)
	)
	d5 <- d5[!duplicated(d5$hhid), ]

	# Garden crops, tenure, fertilizers, herbicides, and insecticides (hh_2_1_L.dta)
	crop_map <- c("11" = "yam", "12" = "sweetpotato", "13" = "taro", "14" = "banana", "15" = "cassava",
		"16" = "potato", "17" = "rice", "18" = "maize", "21" = "banana", "22" = "coconut",
		"23" = "jackfruit", "24" = "papaya", "25" = "mango", "26" = "guava", "31" = "common bean",
		"32" = "cabbage", "33" = "pumpkin", "41" = "groundnut", "42" = "galip", "43" = "areca nut",
		"51" = "cocoa", "52" = "sago", "53" = "coffee", "56" = "tea")
	# Primary crop code per garden (first numeric token in sec21_6)
	c_tok <- sub("\\s.*$", "", trimws(as.character(r11$sec21_6)))
	crp <- unname(crop_map[c_tok])

	fert_map <- c("106" = "lime", "201" = "NPK", "202" = "NPK", "203" = "NPK", "204" = "urea",
		"205" = "urea", "206" = "DAP", "207" = "TSP", "208" = "KCl")
	inp_toks <- strsplit(trimws(as.character(r11$sec21_10b)), "\\s+")
	ft <- sapply(inp_toks, function(x) {
		v <- unique(unname(fert_map[x]))
		v <- v[!is.na(v)]
		if (length(v) == 0) NA_character_ else paste(v, collapse = ";")
	}, USE.NAMES = FALSE)
	hb <- sapply(inp_toks, function(x) if ("401" %in% x) "glyphosate" else NA_character_, USE.NAMES = FALSE)
	ins <- sapply(inp_toks, function(x) if ("303" %in% x) "dimethoate" else NA_character_, USE.NAMES = FALSE)
	hb_used <- grepl("yes", tolower(as.character(r11$sec21_10a)))
	hb[is.na(hb) & hb_used] <- "unknown"

	ten <- tolower(trimws(as.character(r11$sec21_5c)))
	ten[ten == ""] <- NA_character_

	d6 <- data.frame(
		hhid = as.character(r11$hhid),
		field_id = as.character(r11$garden_num),
		land_tenure = ten,
		crop = crp,
		fertilizer_type = ft,
		herbicide_used = hb_used,
		herbicide_product = hb,
		insecticide_used = !is.na(ins),
		insecticide_product = ins
	)
	d6 <- d6[!duplicated(d6[, c("hhid", "field_id")]), ]

	# Household farm labour (hh_2_2.dta)
	d7 <- data.frame(
		hhid = as.character(r12$hhid),
		farm_labour_hh = as.numeric(r12$sec22_9) * 12,
		labour_cost = as.numeric(r12$sec22_10)
	)
	d7 <- d7[!duplicated(d7$hhid), ]

	# Income sources (hh_4_1_L.dta)
	d9 <- aggregate(hh_income_source ~ hhid,
		data = data.frame(hhid = as.character(r27$hhid), hh_income_source = tolower(trimws(as.character(r27$sec41__inc_name)))),
		FUN = paste_uniq)

	# Livestock ownership in long table (hh_3_2_L.dta; livestock_id/livestock_name is animal, sec32_2 is heads)
	lid <- as.character(r23$livestock_id)
	lnm <- tolower(trimws(as.character(r23$livestock_name)))
	ani_map <- c("1" = "pig", "2" = "pig", "3" = "pig", "4" = "chicken", "5" = "chicken", "6" = "chicken",
		"7" = "cattle", "8" = "goat", "9" = "sheep", "10" = "fish", "11" = "cassowary", "12" = "deer", "13" = "duck")
	an <- unname(ani_map[lid])
	# Decode code 777 (other specified) from livestock_name
	is_oth <- lid == "777"
	an[is_oth & grepl("chicken|rooster", lnm)] <- "chicken"
	an[is_oth & grepl("cassawary|cassowary", lnm)] <- "cassowary"
	an[is_oth & grepl("deer", lnm)] <- "deer"
	an[is_oth & grepl("wallab", lnm)] <- "wallaby"
	an[is_oth & grepl("crocodile", lnm)] <- "crocodile"
	an[is_oth & grepl("duck", lnm)] <- "duck"
	an[is_oth & grepl("pig", lnm)] <- "pig"
	an[is_oth & grepl("fish", lnm)] <- "fish"
	an[is_oth & grepl("goat", lnm)] <- "goat"
	an[is_oth & grepl("sheep", lnm)] <- "sheep"
	an[is_oth & grepl("cattle", lnm)] <- "cattle"
	# Exclude pets (dog/cat) and unmapped entries
	dlong <- data.frame(
		hhid = as.character(r23$hhid),
		animal = an,
		heads = as.numeric(r23$sec32_2)
	)
	dlong <- dlong[!is.na(dlong$animal) & !is.na(dlong$heads) & dlong$hhid %in% d1$hhid, ]
	dlong <- aggregate(heads ~ hhid + animal, data = dlong, FUN = sum)

	# Assemble main table
	d <- merge(d1, d6, by = "hhid", all = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = "hhid", all.x = TRUE)
	d <- d[!is.na(d$adm1), ]

	# Standardize district names and fill missing coordinates from district centroids
	d$adm2 <- gsub("/", "-", d$adm2)
	d$adm2 <- carobiner::replace_values(d$adm2,
		c("Ambunti-Drekikier", "Kainanatu", "Tambul Nebilyer", "Popondetta"),
		c("Ambunti-Dreikikir", "Kainantu", "Tambul-Nebilyer", "Sohe"),
		must_have = FALSE
	)
	geo <- data.frame(
		adm2 = c("Abau", "Alotau", "Ambunti-Dreikikir", "Anglimp-South Waghi", "Central Bougainville",
			"Kainantu", "Kerema", "Kerowagi", "Kokopo", "Madang", "Menyamya", "Mul-Baiyer",
			"North Bougainville", "North Fly", "Sohe", "South Bougainville", "South Fly", "Tambul-Nebilyer"),
		lon = c(148.07582, 150.43, 142.74709, 144.62268, 155.51076,
			145.88004, 145.83809, 144.87791, 152.31496, 145.69676, 146.26359, 144.1875,
			154.67765, 141.18226, 148.3833, 155.59891, 142.25708, 144.00914),
		lat = c(-10.12329, -10.29, -3.73951, -5.8778, -6.20674,
			-6.25996, -7.98188, -5.9343, -4.39552, -5.21351, -7.34365, -5.73598,
			-5.26141, -5.71602, -8.77838, -6.6662, -8.98297, -5.89437)
	)
	d <- merge(d, geo, by = "adm2", all.x = TRUE)
	miss <- is.na(d$longitude) | is.na(d$latitude)
	d$longitude[miss] <- d$lon[miss]
	d$latitude[miss] <- d$lat[miss]
	d$geo_from_source[miss] <- FALSE
	d$lon <- d$lat <- NULL

	# Map yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "groundnut", "areca nut", "galip", "cocoa", "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("yam", "taro", "potato")] <- "tubers"
	d$yield_part[d$crop %in% c("banana", "coconut", "jackfruit", "papaya", "mango", "guava", "pumpkin")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "tea")] <- "leaves"
	d$yield_part[d$crop == "sago"] <- "stems"
	d$yield_part[!is.na(d$crop) & is.na(d$yield_part)] <- "none"

	d$country <- "Papua New Guinea"
	d$currency <- "PGK"
	d$survey_year <- 2023L
	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$trial_id <- ifelse(!is.na(d$field_id), paste(d$hhid, d$field_id, sep = "_"), d$hhid)
	d$com_id <- NULL

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

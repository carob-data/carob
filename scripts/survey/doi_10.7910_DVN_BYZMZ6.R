# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: measures used to control soil erosion on the field (also proposed for other survey scripts)

carob_script <- function(path) {

"
Papua New Guinea Rural Household Survey, 2023

The Papua New Guinea Rural Household Survey (2023) collected detailed household-level data on agricultural production, food and non-food consumption and expenditure, and livelihood strategies across 14 provinces, covering communities in the highlands, lowlands, and islands of Papua New Guinea (PNG).

The survey was designed using a purposive sampling strategy based on defined agro-ecological zones, which allows for the analysis of key factors influencing rural households and communities. It is important to note that the survey is not nationally representative; however, given the careful random selection of survey areas, we expect that generalizable relationships between variables affecting socio-economic and other development outcomes in rural PNG communities will be consistently observed across representative samples and in this survey. These factors include those that contribute to more resilient local food systems, diversified employment opportunities, and improved household wellbeing.

The survey encompasses 2,699 households in 270 communities, spanning five agroecological zones. It features detailed modules on a wide range of topics relevant to rural livelihoods, agricultural production, and household wellbeing, including: Household Characteristics, Agricultural Production, Household Assets, Off-farm Activities, Consumption and Expenditure, Economic Shocks and Food Insecurity, Child and Mother Anthropometric Measurements, and Dietary Quality Questionnaire.
"

issues <- "
	The survey has no harvest amounts, so there are no yields. A record is a crop that was growing in a garden at the time of the survey.
	Garden sizes are reported as classes. They were converted to ha with these assumptions: a volleyball court is 18 x 9 m (0.0162 ha) and a rugby field is 100 x 70 m (0.7 ha). 'more than a rugby field' is the reported number of rugby fields, and 'hectare(s)' the reported number of hectares. 'less than 1/2 volleyball court' (94 gardens) is NA. field_size is the size of the garden, not the area of the crop.
	Inputs (fertilizer, organic matter, pesticides) are reported for the garden, without amounts, and the same values are given to all crops of the garden.
	The questionnaire has one code (401) for herbicides, 'Glyphosate; Gramoxone', so that the herbicide product is unknown.
	Coordinates are the mean of the GPS coordinates of the facilities (market, primary school, health center) of the community. 45 of 270 communities have no coordinates; these were filled with coordinates for the district, of which the source was not recorded in the original script.
"

notes <- "
	One record for each household, garden and crop (hh_2_1_L.dta, question 6, 'What crops are planted in this garden now?'). intercrops has the other crops in the garden. The 62 households without a garden are not included.
	'Fresh beans (French, snake, winged)' and 'Leafy greens' are recorded as 'vegetable'. 'Other' crops are 'fruit' (other fruits), 'vegetable' (other vegetables) or 'unknown'.
	variety_type is 'improved' if the household reported the use of improved seed for the crop in the garden (questions 11a and 11b).
	sex, age, civil_status and occupation are for the household head.
	farm_labour_hired is the number of people employed times the months, weeks per month and days per week they were employed in the last year. farm_labour_hh is the number of household members that worked on agriculture times the months, weeks per month and days per week that adult members worked; this assumes that all these members worked as much as the adults.
	hh_income_source has the sources of income in the last 12 months (hh_4_1_L.dta, sources with 'Yes' for question 3).
	Livestock counts (hh_3_2_L.dta) are in the long table (hhid, animal, heads); dogs and cats are excluded.
	Negative GPS elevations were set to NA.
	Not processed: share of the crops sold (sec21_8c, in classes), how long the crop will last (sec21_7), degree of erosion (sec21_9b), the daily wage (sec22_10) and in-kind labour (sec22_11 to sec22_14), forest and fallow land (hh_2_3a), agricultural extension (hh_2_5_L), and the modules on consumption, expenditure, anthropometry, shocks, migration and the community and market surveys.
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
		carob_effort = 4,
		carob_LLM = "Claude Opus 5.6"
	)

	r <- carobiner::read.dta(ff[basename(ff) == "com_l_l.dta"])
	r1 <- carobiner::read.dta(ff[basename(ff) == "hh_1_0.dta"])
	r3 <- carobiner::read.dta(ff[basename(ff) == "hh_1_1_La.dta"])
	r4 <- carobiner::read.dta(ff[basename(ff) == "hh_1_1_Lb.dta"])
	r9 <- carobiner::read.dta(ff[basename(ff) == "hh_1_4.dta"])
	r11 <- carobiner::read.dta(ff[basename(ff) == "hh_2_1_L.dta"])
	r12 <- carobiner::read.dta(ff[basename(ff) == "hh_2_2.dta"])
	r23 <- carobiner::read.dta(ff[basename(ff) == "hh_3_2_L.dta"])
	r27 <- carobiner::read.dta(ff[basename(ff) == "hh_4_1_L.dta"])

### gardens (hh_2_1_L.dta)
	# garden size (ha). volleyball court: 18 x 9 m; rugby field: 100 x 70 m
	size <- c(`1/2 volleyball court` = 0.0081, `volleyball court` = 0.0162, `1/2 rugby field` = 0.35, `rugby field` = 0.7)[as.character(r11$sec21_5a)]
	i <- which(r11$sec21_5a == "more than a rugby field")
	size[i] <- r11$sec21_5b[i] * 0.7
	i <- which(r11$sec21_5a == "hectare(s)")
	size[i] <- r11$sec21_5b[i]

	# inputs used in the garden (codes of question 10b)
	inp <- paste0(" ", trimws(as.character(r11$sec21_10b)), " ")
	anyinp <- r11$sec21_10a == "Yes"
	om <- rep("", nrow(r11))
	omcodes <- c(compost = 101, vermicompost = 102, `farmyard manure` = 103, `green manure` = 104, `poultry litter` = 105, unknown = 777)
	for (j in 1:6) {
		k <- grepl(paste0(" ", omcodes[j], " "), inp)
		om[k] <- paste(om[k], names(omcodes)[j], sep = ";")
	}
	fert <- rep("", nrow(r11))
	# 201: NPK 17-17-17; 202: NPK 20-10-10; 203: NPK 25-5-5; 204: urea; 205: liquid urea; 209: 'Grow Hariap'; 778: other inorganic fertilizer
	fcodes <- c(NPK = "20[123]", urea = "20[45]", DAP = "206", TSP = "207", KCl = "208", unknown = "209|778")
	for (j in 1:6) {
		k <- grepl(paste0(" (", fcodes[j], ") "), inp)
		fert[k] <- paste(fert[k], names(fcodes)[j], sep = ";")
	}
	ins <- rep("", nrow(r11))
	# 303: Dimethoate; 304: Cypermethrin; 305: Dursban
	icodes <- c(dimethoate = 303, cypermethrin = 304, chlorpyrifos = 305)
	for (j in 1:3) {
		k <- grepl(paste0(" ", icodes[j], " "), inp)
		ins[k] <- paste(ins[k], names(icodes)[j], sep = ";")
	}
	fung <- rep("", nrow(r11))
	# 301: Dithane; 302: Ridomil; 306: Tilt; 315: Copper; 318: Daconil
	gcodes <- c(mancozeb = 301, metalaxyl = 302, propiconazole = 306, copper = 315, chlorothalonil = 318)
	for (j in 1:5) {
		k <- grepl(paste0(" ", gcodes[j], " "), inp)
		fung[k] <- paste(fung[k], names(gcodes)[j], sep = ";")
	}
	herb <- grepl(" 401 ", inp)

	ero <- paste0(" ", trimws(as.character(r11$sec21_9d)), " ")
	erosion <- rep("", nrow(r11))
	enms <- c("terraces", "forest trees maintained", "trenches", "trees or bushes planted", "groundcover maintained", "water drainage", "mulching", "beds/ridges", "other")
	ecodes <- c(1:8, 777)
	for (j in 1:9) {
		k <- grepl(paste0(" ", ecodes[j], " "), ero)
		erosion[k] <- paste(erosion[k], enms[j], sep = ";")
	}
	erosion[which(r11$sec21_9c == "No")] <- "none"

	g <- data.frame(
		hhid = as.character(r11$hhid),
		field_id = as.character(r11$garden_num),
		field_size = size,
		land_tenure = tolower(trimws(as.character(r11$sec21_5c))),
		OM_used = om != "",
		OM_type = gsub("^;", "", om),
		fertilizer_used = fert != "",
		fertilizer_type = gsub("^;", "", fert),
		lime_used = grepl(" 106 ", inp),
		insecticide_used = ins != "",
		insecticide_product = gsub("^;", "", ins),
		fungicide_used = fung != "",
		fungicide_product = gsub("^;", "", fung),
		herbicide_used = herb,
		herbicide_product = ifelse(herb, "unknown", "none"),
		erosion_control = gsub("^;", "", erosion),
		crops = trimws(as.character(r11$sec21_6)),
		improved = paste0(" ", trimws(as.character(r11$sec21_11b)), " "),
		interview_date = as.character(r11$today)
	)
	g$land_tenure[which(g$land_tenure %in% c("", "don't know"))] <- NA
	g$OM_type[!g$OM_used] <- "none"
	g$fertilizer_type[!g$fertilizer_used] <- "none"
	g$insecticide_product[!g$insecticide_used] <- "none"
	g$fungicide_product[!g$fungicide_used] <- "none"
	g$erosion_control[g$erosion_control == ""] <- NA

	# one record for each crop in the garden
	crops <- strsplit(g$crops, "\\s+")
	n <- sapply(crops, length)
	d <- g[rep(1:nrow(g), n), ]
	d$code <- unlist(crops)
	d$crops <- NULL
	# 555 is "not applicable"
	d <- d[d$code != "555", ]
	d$variety_type <- NA
	for (i in which(d$improved != "  ")) {
		if (grepl(paste0(" ", d$code[i], " "), d$improved[i])) d$variety_type[i] <- "improved"
	}
	d$improved <- NULL

	# codes of the questionnaire (garden_crop_vl). 14: cooking banana/plantain; 21: banana (eating, fruit); 13: taro or taro kongkong;
	# 31: fresh beans (e.g. French, snake, winged); 32: leafy greens; 33: squash or pumpkin; 43: betel nut; 44: other nuts;
	# 777: other grain, root or tuber; 778: other fruits; 779: other vegetables; 780: other crop
	codes <- c(11:18, 21:26, 31:33, 41:44, 51:56, 777:780)
	crpnms <- c("yam", "sweetpotato", "taro", "plantain", "cassava", "potato", "rice", "maize",
		"banana", "coconut", "breadfruit", "papaya", "mango", "guava",
		"vegetable", "vegetable", "pumpkin",
		"groundnut", "galip", "areca nut", "unknown",
		"cocoa", "sago", "coffee", "oil palm", "vanilla", "tea",
		"unknown", "fruit", "vegetable", "unknown")
	d$crop <- crpnms[match(d$code, codes)]
	d$code <- NULL
	d <- unique(d)

	d$intercrops <- NA
	gk <- paste(d$hhid, d$field_id)
	crops <- tapply(d$crop, gk, function(x) x)
	for (i in 1:nrow(d)) {
		oth <- unique(crops[[gk[i]]])
		oth <- oth[!(oth %in% c(d$crop[i], "unknown"))]
		d$intercrops[i] <- if (length(oth) > 0) paste(sort(oth), collapse = ";") else "none"
	}

### household
	com <- aggregate(r[, c("l2latitude", "l2longitude")], list(community = as.character(r$community)), mean, na.rm = TRUE)
	elv <- r$l2altitude
	elv[which(elv < 0)] <- NA
	com$elevation <- aggregate(elv, list(community = as.character(r$community)), mean, na.rm = TRUE)$x
	com$elevation[is.nan(com$elevation)] <- NA
	names(com)[2:3] <- c("latitude", "longitude")
	com$latitude <- round(com$latitude, 4)
	com$longitude <- round(com$longitude, 4)
	com$elevation <- round(com$elevation)

	x <- data.frame(
		hhid = as.character(r1$hhid),
		community = as.character(r1$community),
		adm1 = trimws(gsub(" Province", "", as.character(r1$province))),
		adm2 = trimws(gsub(" District", "", as.character(r1$district))),
		adm3 = trimws(as.character(r1$llg))
	)
	x <- merge(x, com, by = "community", all.x = TRUE)
	x$community <- NULL
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	# household head, and number of members
	head <- which(r3$sec11_2_relat2hd == "head")
	x <- data.frame(
		hhid = as.character(r3$hhid),
		pid = r3$pid,
		age = as.numeric(r3$sec11_4a),
		sex = tolower(trimws(as.character(r3$sec11_3_gender)))
	)[head, ]
	# 888 is "do not know"
	x$age[which(x$age > 120)] <- NA
	x4 <- data.frame(
		hhid = as.character(r4$hhid),
		pid = r4$pid,
		civil_status = tolower(trimws(as.character(r4$sec11_7))),
		occupation = tolower(trimws(as.character(r4$sec11_8)))
	)
	x4$civil_status[grepl("^don.t know$|^refused$", x4$civil_status)] <- NA
	x4$occupation[which(x4$occupation == "not applicable")] <- NA
	x <- merge(x, x4, by = c("hhid", "pid"), all.x = TRUE)
	x$pid <- NULL
	n <- aggregate(r3[, c("child_u12", "child_u5", "adult_male", "adult_female")], list(hhid = as.character(r3$hhid)), sum, na.rm = TRUE)
	names(n)[-1] <- c("hh_child_12", "hh_child_5", "hh_adult_men", "hh_adult_women")
	n$hh_size <- aggregate(r3$pid, list(hhid = as.character(r3$hhid)), length)$x
	x <- merge(x, n, by = "hhid", all = TRUE)
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	# languages (hh_1_4.dta); codes of the questionnaire (lang_vl)
	lcodes <- c(1:6, 777)
	lnms <- c("Tok Pisin", "Hiri Motu", "Unserdeutsch", "English", "Kuanua", "local", "other")
	lng <- paste0(" ", trimws(as.character(r9$sec14_1)), " ")
	language <- rep("", nrow(r9))
	for (j in 1:7) {
		k <- grepl(paste0(" ", lcodes[j], " "), lng)
		language[k] <- paste(language[k], lnms[j], sep = ";")
	}
	language <- gsub("^;", "", language)
	language[language == ""] <- NA
	x <- data.frame(hhid = as.character(r9$hhid), language = language)
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	# farm labour in the last year (hh_2_2.dta), in person-days
	nwork <- lengths(strsplit(trimws(as.character(r12$sec22_1)), "\\s+"))
	x <- data.frame(
		hhid = as.character(r12$hhid),
		farm_labour_hh = nwork * r12$sec22_2 * r12$sec22_3 * r12$sec22_4,
		farm_labour_hired = r12$sec22_6 * r12$sec22_7 * r12$sec22_8 * r12$sec22_9
	)
	x$farm_labour_hired[which(r12$sec22_5 == "No")] <- 0
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	# income sources in the last 12 months (hh_4_1_L.dta)
	inms <- c("crops", "livestock", "fishing", "betelnut", "family business", "government wage", "private sector wage", "other wage")
	x <- data.frame(hhid = as.character(r27$hhid), src = inms[match(r27$sec41__inc_id, c(1:7, 777))])[which(r27$sec41_3 == "Yes"), ]
	x <- aggregate(x["src"], x["hhid"], paste, collapse = ";")
	names(x)[2] <- "hh_income_source"
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	# livestock, in the long table (hh_3_2_L.dta; livestock_id/livestock_name is animal, sec32_2 is heads)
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
	dlong <- dlong[!is.na(dlong$animal) & !is.na(dlong$heads) & dlong$hhid %in% d$hhid, ]
	dlong <- aggregate(heads ~ hhid + animal, data = dlong, FUN = sum)

	# district names, and coordinates for the districts for communities without GPS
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
	d$geo_from_source <- !miss
	d$longitude[miss] <- d$lon[miss]
	d$latitude[miss] <- d$lat[miss]
	d$lon <- d$lat <- NULL

	d$yield_part <- "none"
	d$country <- "Papua New Guinea"
	d$currency <- "PGK"
	d$survey_year <- 2023L
	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

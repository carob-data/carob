# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: beans, banana food, banana beer, banana sweet, black wattle, curry, bush, trees, plantation trees, other forest trees, other
# yield_part: bolls
# fertilizer_type: nitrate, phosphate, potash, mixed

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
Uganda - National Panel Survey 2010-2011

The Uganda National Panel Survey (UNPS) was carried out to collect high quality data on key outcome indicators such as poverty, service delivery, employment and to monitor government's development programs like the National Development Plan (NDP) on an annual basis. The 2010/11 survey collected information on socio-economic characteristics at household, individual and community levels.The UNPS 2010/11 was comprised of six modules: the Socio-Economic, Woman, Agriculture, Fisheries, Community and Market Price modules. The survey covered 3,200 households that were scientifically selected and followed for re-interview in 2009/10 and 2010/11. The objectives of the survey were: 1) To provide information required for monitoring the NDP and other development objectives like the JAF, MDGs as well as specific programs such as the National Agricultural Advisory Services (NAADS) among others. 2) To provide high quality nationally representative information on income dynamics at the household level as well as annual consumption expenditure estimates to monitor poverty in years between Uganda National Household Surveys (UNHS). 3) To supply regular data on agriculture in order to characterize and monitor the performance of the agricultural sector.
"

	issues <- "
	Crop codes 891 and 991 are absent from the crop annex.
	Survey district MIYANA has no published coordinates.
	Some households have a blank district and no published coordinates.
	Duplicate crop rows disagree on area or share; yield is left missing.
	Harvest rows without a usable conversion stay missing.
	Fertilizer grades for nitrate, phosphate, potash, and mixed are not stated.
	Plot fertilizer is not split across intercrops.
	Beans species is not named; beans is kept as reported.
	Very small plot areas give extreme yields; kept as reported.
"

	notes <- "
	Public coordinates are offset; uncertainty is 2000 m urban and 10000 m rural.
	Missing coordinates use the GADM 4.1 district centroid.
	adm1 is the modal GADM 4.1 district of published coordinates for the survey district.
	Blank or unmatched districts with coordinates use the GADM district of that point.
	Parish is stored as location.
	Region codes follow the 2010 DDI: 0 Kampala, 1 Central, 2 Eastern, 3 Northern, 4 Western.
	Section A is the first season of 2010; section B is the second season of 2010.
	Plot area is acres converted with 1 acre = 0.4046863 ha.
	Crop area uses the recorded mixed-stand percent.
	Harvest kilograms use quantity times the recorded conversion factor.
	Kilogram unit 1 uses quantity when the factor is missing.
	Sack units 9-12 use 120, 100, 80, and 50 kg when the factor is missing.
	Condition rows are summed by household, parcel, plot, and crop.
	Organic and inorganic fertilizer quantities are kilograms on the questionnaire.
	No inorganic fertilizer is stored as amount 0 and type none.
	Beans, dodo, banana types, and land-use names are kept as reported.
	MISSING: planting date, harvest year, harvest moisture.
	NOT PROCESSED: seed quantity, labour, sales, livestock, household modules, pesticide quantity.
	get_metadata returns an empty abstract; the catalog abstract is copied above.
"

	uri <- "doi:10.48529/w2d8-t244"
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
		carob_completion = 70,
		carob_effort = 0,
		data_citation = "Uganda Bureau of Statistics. Uganda - National Panel Survey 2010-2011. World Bank. https://doi.org/10.48529/w2d8-t244"
	)

	find1 <- function(name) {
		hit <- ff[basename(ff) == name]
		# stopifnot(length(hit) == 1)
		hit
	}
	rd <- function(name) read.csv(find1(name), colClasses = "character", na.strings = c("", "NA"))

	r3a <- rd("AGSEC3A.csv")
	r3b <- rd("AGSEC3B.csv")
	r4a <- rd("AGSEC4A.csv")
	r4b <- rd("AGSEC4B.csv")
	r5a <- rd("AGSEC5A.csv")
	r5b <- rd("AGSEC5B.csv")
	rh <- rd("GSEC1.csv")
	rg <- rd("UNPS_Geovars_1011.csv")

	# stopifnot(!anyDuplicated(rh$HHID))
	# stopifnot(!anyDuplicated(rg$HHID))
	# stopifnot(!anyDuplicated(r3a[, c("HHID", "prcid", "pltid")]))
	# stopifnot(!anyDuplicated(r3b[, c("HHID", "prcid", "pltid")]))

	acre_ha <- 0.4046863
	crop_map <- c(
		"111" = "wheat", "112" = "barley", "120" = "rice", "130" = "maize",
		"141" = "finger millet", "150" = "sorghum", "210" = "beans", "221" = "pea",
		"222" = "cowpea", "223" = "pigeon pea", "224" = "chickpea", "310" = "groundnut",
		"320" = "soybean", "330" = "sunflower", "340" = "sesame", "410" = "cabbage",
		"420" = "tomato", "430" = "carrot", "440" = "onion", "450" = "pumpkin",
		"460" = "dodo", "470" = "eggplant", "510" = "sugarcane", "520" = "cotton",
		"530" = "tobacco", "610" = "potato", "620" = "sweetpotato", "630" = "cassava",
		"640" = "yam", "650" = "taro", "700" = "orange", "710" = "papaya",
		"720" = "pineapple", "741" = "banana food", "742" = "banana beer", "744" = "banana sweet",
		"750" = "mango", "760" = "jackfruit", "770" = "avocado", "780" = "passion fruit",
		"810" = "coffee", "811" = "arabica coffee", "812" = "robusta coffee", "820" = "cocoa",
		"830" = "tea", "840" = "ginger", "850" = "curry", "860" = "oil palm",
		"870" = "vanilla", "880" = "black wattle", "890" = "other", "910" = "pasture",
		"920" = "pasture", "930" = "none", "940" = "bush", "950" = "trees",
		"960" = "plantation trees", "970" = "bamboo", "990" = "other forest trees"
	)
	part_map <- c(
		wheat = "grain", barley = "grain", rice = "grain", maize = "grain",
		"finger millet" = "grain", sorghum = "grain", beans = "seed", pea = "seed",
		cowpea = "seed", "pigeon pea" = "seed", chickpea = "seed", groundnut = "seed",
		soybean = "seed", sunflower = "seed", sesame = "seed", cabbage = "leaves",
		tomato = "fruit", carrot = "roots", onion = "bulbs", pumpkin = "fruit",
		dodo = "leaves", eggplant = "fruit", sugarcane = "stems", cotton = "bolls",
		tobacco = "leaves", potato = "tubers", sweetpotato = "roots", cassava = "roots",
		yam = "tubers", taro = "roots", orange = "fruit", papaya = "fruit",
		pineapple = "fruit", "banana food" = "fruit", "banana beer" = "fruit", "banana sweet" = "fruit",
		mango = "fruit", jackfruit = "fruit", avocado = "fruit", "passion fruit" = "fruit",
		coffee = "seed", "arabica coffee" = "seed", "robusta coffee" = "seed", cocoa = "seed",
		tea = "leaves", ginger = "rhizome", curry = "leaves", "oil palm" = "fruit",
		vanilla = "fruit", pasture = "aboveground biomass", none = "none", bamboo = NA
	)
	region_map <- c("0" = "Kampala", "1" = "Central", "2" = "Eastern", "3" = "Northern", "4" = "Western")
	adm_map <- c(
		"ADJUMANI" = "Adjumani", "ALEBTONG" = "Lira", "AMOLATAR" = "Lira", "AMUDAT" = "Nakapiripirit",
		"AMURIA" = "Katakwi", "AMURU" = "Gulu", "APAC" = "Apac", "ARUA" = "Arua",
		"BUDAKA" = "Pallisa", "BUDUDA" = "Mbale", "BUGIRI" = "Bugiri", "BUHWEJU" = "Bushenyi",
		"BUIKWE" = "Mukono", "BUKEDEA" = "Kumi", "BUKOMANSIMBI" = "Masaka", "BUKWO" = "Kapchorwa",
		"BULAMBULI" = "Sironko", "BULIISA" = "Masindi", "BUNDIBUGYO" = "Bundibugyo", "BUSHENYI" = "Bushenyi",
		"BUSIA" = "Busia", "BUTALEJA" = "Tororo", "BUVUMA" = "Mayuge", "BUYENDE" = "Kamuli",
		"DOKOLO" = "Lira", "GOMBA" = "Mpigi", "GULU" = "Gulu", "HOIMA" = "Hoima",
		"IBANDA" = "Mbarara", "IGANGA" = "Iganga", "ISINGIRO" = "Mbarara", "JINJA" = "Jinja",
		"KAABONG" = "Kotido", "KABALE" = "Kabale", "KABAROLE" = "Kabarole", "KALANGALA" = "Kalangala",
		"KALIRO" = "Kamuli", "KALUNGU" = "Masaka", "KAMPALA" = "Kampala", "KAMULI" = "Kamuli",
		"KAMWENGE" = "Kamwenge", "KANUNGU" = "Kanungu", "KAPCHORWA" = "Kapchorwa", "KASESE" = "Kasese",
		"KATAKWI" = "Katakwi", "KAYUNGA" = "Kayunga", "KIBAALE" = "Kibale", "KIBOGA" = "Kiboga",
		"KIBUKU" = "Pallisa", "KIRUHURA" = "Mbarara", "KIRYANDONGO" = "Masindi", "KISORO" = "Kisoro",
		"KITGUM" = "Kitgum", "KOBOKO" = "Arua", "KOLE" = "Apac", "KOTIDO" = "Kotido",
		"KUMI" = "Kumi", "KYANKWANZI" = "Kiboga", "KYEGEGWA" = "Kyenjojo", "KYENJOJO" = "Kyenjojo",
		"LAMWO" = "Kitgum", "LIRA" = "Lira", "LUUKA" = "Iganga", "LUWEERO" = "Luwero",
		"LWENGO" = "Masaka", "LYANTONDE" = "Rakai", "MANAFWA" = "Mbale", "MARACHA" = "Arua",
		"MASAKA" = "Masaka", "MASINDI" = "Masindi", "MAYUGE" = "Mayuge", "MBALE" = "Mbale",
		"MBARARA" = "Mbarara", "MITOOMA" = "Bushenyi", "MITYANA" = "Mubende", "MIYANA" = NA,
		"MOROTO" = "Moroto", "MOYO" = "Moyo", "MPIGI" = "Mpigi", "MUBENDE" = "Mubende",
		"MUKONO" = "Mukono", "NAKAPIRIPIRIT" = "Nakapiripirit", "NAKASEKE" = "Luwero", "NAKASONGOLA" = "Nakasongola",
		"NAMAYINGO" = "Bugiri", "NAMUTUMBA" = "Iganga", "NAPAK" = "Moroto", "NEBBI" = "Nebbi",
		"NGORA" = "Kumi", "NTOROKO" = "Bundibugyo", "NTUNGAMO" = "Ntungamo", "OTUKE" = "Lira",
		"OYAM" = "Apac", "PALLISA" = "Pallisa", "RAKAI" = "Rakai", "RUBIRIZI" = "Bushenyi",
		"RUKUNGIRI" = "Rukungiri", "SERERE" = "Soroti", "SHEEMA" = "Bushenyi", "SIRONKO" = "Sironko",
		"SOROTI" = "Soroti", "SSEMBABULE" = "Sembabule", "TORORO" = "Tororo", "WAKISO" = "Wakiso",
		"YUMBE" = "Yumbe", "ZOMBO" = "Nebbi"
	)
	gadm <- data.frame(
		adm1 = c("Adjumani", "Apac", "Arua", "Bugiri", "Bundibugyo", "Bushenyi", "Busia", "Gulu", "Hoima", "Iganga", "Jinja", "Kabale", "Kabarole", "Kaberamaido", "Kalangala", "Kampala", "Kamuli", "Kamwenge", "Kanungu", "Kapchorwa", "Kasese", "Katakwi", "Kayunga", "Kibale", "Kiboga", "Kisoro", "Kitgum", "Kotido", "Kumi", "Kyenjojo", "Lira", "Luwero", "Masaka", "Masindi", "Mayuge", "Mbale", "Mbarara", "Moroto", "Moyo", "Mpigi", "Mubende", "Mukono", "Nakapiripirit", "Nakasongola", "Nebbi", "Ntungamo", "Pader", "Pallisa", "Rakai", "Rukungiri", "Sembabule", "Sironko", "Soroti", "Tororo", "Wakiso", "Yumbe"),
		lon = c(31.76873, 32.57184, 31.10186, 33.79443, 30.22431, 30.14137, 34.00604, 32.05269, 31.155, 33.52725, 33.21053, 29.97626, 30.29012, 33.22206, 32.28869, 32.593, 33.19623, 30.49392, 29.726, 34.57568, 30.00409, 33.85631, 32.89065, 31.08017, 31.76398, 29.68262, 32.95363, 33.9635, 33.96843, 30.80675, 33.07374, 32.32974, 31.67205, 31.81731, 33.50449, 34.29659, 30.7828, 34.39153, 31.67129, 31.91941, 31.66751, 32.92508, 34.65001, 32.42471, 31.15846, 30.2759, 33.1136, 33.80661, 31.39429, 29.88924, 31.33965, 34.34404, 33.46327, 34.02858, 32.4477, 31.2877),
		lat = c(3.22862, 2.11937, 3.05633, 0.42602, 0.86963, -0.41756, 0.42114, 2.77954, 1.38601, 0.78116, 0.57447, -1.22147, 0.59759, 1.76108, -0.3725, 0.32246, 1.10905, 0.22761, -0.81436, 1.36808, 0.12037, 2.01875, 0.97603, 0.94448, 1.01421, -1.21987, 3.4895, 3.29886, 1.44099, 0.57163, 2.11498, 0.96596, -0.29152, 1.89092, 0.37238, 0.96923, -0.4341, 2.50452, 3.53056, 0.1622, 0.50205, 0.36114, 1.86553, 1.35491, 2.48071, -0.93888, 2.92372, 1.14959, -0.63189, -0.70532, -0.02317, 1.29623, 1.60967, 0.78385, 0.33564, 3.52379),
		rad = c(51526, 74411, 76899, 75029, 60377, 53937, 23483, 99188, 61877, 39611, 20751, 37066, 50906, 41825, 48874, 12306, 58687, 48327, 44933, 30449, 47902, 58321, 57416, 60730, 58983, 25305, 88695, 104187, 47174, 50419, 99891, 71787, 244760, 65195, 48474, 31370, 83073, 86194, 44493, 68963, 79666, 80122, 64444, 53254, 46957, 41060, 75258, 50370, 73933, 44930, 44125, 32494, 52510, 35163, 46104, 42595),
		stringsAsFactors = FALSE
	)

	num <- function(x) as.numeric(x)
	crop_name <- function(code, other = NULL) {
		code <- as.character(num(code))
		out <- unname(crop_map[code])
		if (!is.null(other)) {
			other <- tolower(trimws(other))
			use <- code %in% c("890", "990", "991") & !is.na(other) & other != ""
			out[use] <- other[use]
		}
		out
	}
	# Convert one harvest quantity to kilograms.
	harv_kg <- function(qty, unit, factor) {
		qty <- num(qty)
		unit <- num(unit)
		factor <- num(factor)
		kg <- qty * factor
		miss <- is.na(factor) & !is.na(qty)
		kg[miss & !is.na(unit) & unit == 1] <- qty[miss & !is.na(unit) & unit == 1]
		kg[miss & !is.na(unit) & unit == 9] <- qty[miss & !is.na(unit) & unit == 9] * 120
		kg[miss & !is.na(unit) & unit == 10] <- qty[miss & !is.na(unit) & unit == 10] * 100
		kg[miss & !is.na(unit) & unit == 11] <- qty[miss & !is.na(unit) & unit == 11] * 80
		kg[miss & !is.na(unit) & unit == 12] <- qty[miss & !is.na(unit) & unit == 12] * 50
		kg
	}
	sum_harv <- function(r, qty, unit, factor, keys) {
		kg <- harv_kg(r[[qty]], r[[unit]], r[[factor]])
		q <- num(r[[qty]])
		bad <- !is.na(q) & q > 0 & is.na(kg)
		key <- do.call(paste, c(r[keys], sep = "|"))
		uk <- unique(key)
		out <- data.frame(key = uk, prod_kg = NA_real_, stringsAsFactors = FALSE)
		for (i in seq_along(uk)) {
			j <- key == uk[i]
			if (any(bad[j])) next
			out$prod_kg[i] <- sum(kg[j], na.rm = TRUE)
			if (all(is.na(kg[j]))) out$prod_kg[i] <- NA_real_
		}
		parts <- strsplit(out$key, "|", fixed = TRUE)
		for (k in seq_along(keys)) out[[keys[k]]] <- vapply(parts, `[`, character(1), k)
		out$key <- NULL
		out
	}
	fert_plot <- function(r, om_used, om_kg, in_used, in_type, in_kg) {
		n <- nrow(r)
		om <- num(r[[om_used]])
		ik <- num(r[[in_kg]])
		iu <- num(r[[in_used]])
		it <- num(r[[in_type]])
		OM_used <- rep(NA, n)
		OM_used[!is.na(om) & om == 1] <- TRUE
		OM_used[!is.na(om) & om == 2] <- FALSE
		OM_kg <- num(r[[om_kg]])
		OM_kg[!is.na(om) & om == 2] <- 0
		fert_kg <- ik
		ftype <- rep(NA_character_, n)
		none <- !is.na(iu) & iu == 2
		ftype[none] <- "none"
		fert_kg[none] <- 0
		on <- !is.na(iu) & iu == 1
		lab <- c("1" = "nitrate", "2" = "phosphate", "3" = "potash", "4" = "mixed")
		ftype[on] <- unname(lab[as.character(it[on])])
		data.frame(OM_used = OM_used, OM_kg = OM_kg, fert_kg = fert_kg, fertilizer_type = ftype, stringsAsFactors = FALSE)
	}
	crop_rows <- function(r, season, parcel, plot, stand, acres, pct, seed) {
		plot_ha <- num(r[[acres]]) * acre_ha
		plot_ha[!is.na(plot_ha) & plot_ha <= 0] <- NA
		st <- num(r[[stand]])
		share <- rep(NA_real_, nrow(r))
		share[!is.na(st) & st == 1] <- 1
		share[!is.na(st) & st == 2] <- num(r[[pct]])[!is.na(st) & st == 2] / 100
		vt <- rep(NA_character_, nrow(r))
		sd <- num(r[[seed]])
		vt[!is.na(sd) & sd == 1] <- "traditional"
		vt[!is.na(sd) & sd == 2] <- "improved"
		data.frame(
			hhid = r$HHID,
			parcel = r[[parcel]],
			plot = r[[plot]],
			crop_code = as.character(num(r$cropID)),
			crop = crop_name(r$cropID),
			season = season,
			field_size = plot_ha,
			crop_ha = plot_ha * share,
			variety_type = vt,
			stringsAsFactors = FALSE
		)
	}

	d4a <- crop_rows(r4a, "first", "prcid", "pltid", "a4aq7", "a4aq8", "a4aq9", "a4aq13")
	d4b <- crop_rows(r4b, "second", "prcid", "pltid", "a4bq7", "a4bq8", "a4bq9", "a4bq13")
	# Harvest cannot be split when the same crop code is repeated on one plot.
	d4a$crop_dup <- duplicated(paste(d4a$hhid, d4a$parcel, d4a$plot, d4a$crop_code)) | duplicated(paste(d4a$hhid, d4a$parcel, d4a$plot, d4a$crop_code), fromLast = TRUE)
	d4b$crop_dup <- duplicated(paste(d4b$hhid, d4b$parcel, d4b$plot, d4b$crop_code)) | duplicated(paste(d4b$hhid, d4b$parcel, d4b$plot, d4b$crop_code), fromLast = TRUE)
	h5a <- sum_harv(r5a, "a5aq6a", "a5aq6c", "a5aq6d", c("HHID", "prcid", "pltid", "cropID"))
	h5b <- sum_harv(r5b, "a5bq6a", "a5bq6c", "a5bq6d", c("HHID", "prcid", "pltid", "cropID"))
	names(h5a)[names(h5a) == "HHID"] <- "hhid"
	names(h5a)[names(h5a) == "prcid"] <- "parcel"
	names(h5a)[names(h5a) == "pltid"] <- "plot"
	names(h5a)[names(h5a) == "cropID"] <- "crop_code"
	names(h5b)[names(h5b) == "HHID"] <- "hhid"
	names(h5b)[names(h5b) == "prcid"] <- "parcel"
	names(h5b)[names(h5b) == "pltid"] <- "plot"
	names(h5b)[names(h5b) == "cropID"] <- "crop_code"
	h5a$crop_code <- as.character(num(h5a$crop_code))
	h5b$crop_code <- as.character(num(h5b$crop_code))

	fa <- fert_plot(r3a, "a3aq4", "a3aq5", "a3aq14", "a3aq15", "a3aq16")
	d3a <- data.frame(hhid = r3a$HHID, parcel = r3a$prcid, plot = r3a$pltid, fa,
		biocide_used = ifelse(num(r3a$a3aq26) == 1, TRUE, ifelse(num(r3a$a3aq26) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)
	fb <- fert_plot(r3b, "a3bq4", "a3bq5", "a3bq14", "a3bq15", "a3bq16")
	d3b <- data.frame(hhid = r3b$HHID, parcel = r3b$prcid, plot = r3b$pltid, fb,
		biocide_used = ifelse(num(r3b$a3bq26) == 1, TRUE, ifelse(num(r3b$a3bq26) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)

	d4a <- merge(d4a, h5a, by = c("hhid", "parcel", "plot", "crop_code"), all.x = TRUE)
	d4b <- merge(d4b, h5b, by = c("hhid", "parcel", "plot", "crop_code"), all.x = TRUE)
	d4a$prod_kg[d4a$crop_dup] <- NA
	d4b$prod_kg[d4b$crop_dup] <- NA
	d4a <- merge(d4a, d3a, by = c("hhid", "parcel", "plot"), all.x = TRUE)
	d4b <- merge(d4b, d3b, by = c("hhid", "parcel", "plot"), all.x = TRUE)
	d <- carobiner::bindr(d4a, d4b)

	dh <- data.frame(
		hhid = rh$HHID,
		survey = toupper(trimws(rh$h1aq1)),
		region = unname(region_map[as.character(num(rh$region))]),
		urban = num(rh$urban),
		location = carobiner::fix_name(rh$h1aq4b, "title"),
		stringsAsFactors = FALSE
	)
	dh$adm1 <- unname(adm_map[dh$survey])
	gadm_hit <- is.na(dh$adm1) & carobiner::fix_name(dh$survey, "title") %in% gadm$adm1
	dh$adm1[gadm_hit] <- carobiner::fix_name(dh$survey[gadm_hit], "title")
	# Blank or unmatched district names with published coordinates.
	gps_adm <- c(
		"1073000809" = "Mubende",
		"110100010205" = "Rakai",
		"2103300030402" = "Kiboga",
		"2103300030706" = "Kiboga",
		"2105300120203" = "Masaka",
		"2106300050603" = "Luwero",
		"2108300270905" = "Wakiso",
		"2108300330205" = "Mukono",
		"2112300060503" = "Kayunga",
		"2212300091005" = "Tororo",
		"2302300080102" = "Apac",
		"2302300351202" = "Apac",
		"2302300351204" = "Apac",
		"2307300220102" = "Lira",
		"2321300280802" = "Apac",
		"3203001807" = "Arua",
		"413300021007" = "Kamwenge",
		"413300021009" = "Kamwenge"
	)
	gps_hit <- is.na(dh$adm1) & dh$hhid %in% names(gps_adm)
	dh$adm1[gps_hit] <- unname(gps_adm[dh$hhid[gps_hit]])
	dgeo <- data.frame(
		hhid = rg$HHID,
		longitude = num(rg$lon_mod),
		latitude = num(rg$lat_mod),
		elevation = num(rg$srtm_uga),
		stringsAsFactors = FALSE
	)
	d <- merge(d, dh, by = "hhid", all.x = TRUE)
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)
	d <- merge(d, gadm, by = "adm1", all.x = TRUE)

	miss_gps <- is.na(d$longitude) | is.na(d$latitude)
	d$longitude[miss_gps] <- d$lon[miss_gps]
	d$latitude[miss_gps] <- d$lat[miss_gps]
	d$geo_from_source <- !miss_gps
	d$geo_uncertainty <- NA_real_
	d$geo_uncertainty[!miss_gps & !is.na(d$urban) & d$urban == 1] <- 2000
	d$geo_uncertainty[!miss_gps & !is.na(d$urban) & d$urban == 0] <- 10000
	d$geo_uncertainty[miss_gps] <- d$rad[miss_gps]
	d$geo_source <- NA_character_
	d$geo_source[!miss_gps] <- "LSMS public offset coordinates"
	d$geo_source[miss_gps & !is.na(d$lon)] <- "GADM 4.1 district centroid"
	d$elevation[miss_gps] <- NA

	d$yield <- d$prod_kg / d$crop_ha
	d$yield[is.na(d$crop_ha) | d$crop_ha <= 0] <- NA
	d$yield_part <- unname(part_map[d$crop])
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$OM_amount <- d$OM_kg / d$field_size
	d$N_fertilizer <- ifelse(!is.na(d$fertilizer_type) & d$fertilizer_type == "none", 0, NA)
	d$P_fertilizer <- d$N_fertilizer
	d$K_fertilizer <- d$N_fertilizer
	d$country <- "Uganda"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$hhid, d$parcel, d$plot, d$season, sep = "_")
	d$field_id <- paste(d$hhid, d$parcel, sep = "_")
	d$intercropped <- NA
	# Harmonize documented spelling variants and local crop names.
	# Reference: https://ncdc.go.ug/wp-content/uploads/2024/02/Agriculture_prototype_1.pdf
	crop_alias <- c(
		"dodo" = "amaranth"
	)
	alias <- match(d$crop, names(crop_alias))
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	d$intercrops <- NA_character_
	key <- paste(d$hhid, d$parcel, d$plot, d$season, sep = "_")
	for (i in split(seq_along(key), key)) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops) & crops != "none"]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = ";")
		} else if (length(crops) == 1) {
			d$intercropped[i] <- FALSE
		}
	}
	d$trial_id <- paste(d$hhid, d$parcel, d$plot, d$season, d$crop_code, d$crop, sep = "_")
	d$trial_id <- make.unique(d$trial_id)
	d$location[d$location == ""] <- NA

	d$crop_area <- d$crop_ha

	d[c("OM_kg", "crop_code", "crop_dup", "crop_ha", "fert_kg", "lat", "lon", "parcel", "plot", "prod_kg", "rad", "survey", "urban")] <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

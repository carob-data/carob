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
Uganda - National Panel Survey 2019-2020

The UNPS aims at producing annual estimates in key policy areas; and providing a platform for experimenting with and assessing national policies and programs. Explicitly, the objectives of the UNPS include: 1. To provide information required for monitoring the National Development Strategy, of major programs such as National Agricultural Advisory Services (NAADS) and General Budget Support, and also to provide information for the compilation of the National Accounts (e.g. agricultural production); 2. To provide high quality nationally representative information on income dynamics at the household level as well as information on service delivery and consumption expenditure estimates annually; to monitor poverty and service outcomes in interim years of other national survey efforts, such as the Uganda National Household Survey (UNHS), Uganda Demographic and Health Survey (UDHS) and National Service Delivery Surveys (NSDS); 3. To provide a framework for low-cost experimentation with different policy interventions to e.g. reduce teacher absenteeism, improve ante-natal and post-natal care, and assess the effect of subsidies on agricultural inputs among others; 4. To provide a framework for policy oriented analysis and capacity building substantiated with the UGDR and support to other research which feed into the Annual Policy Implementation Review; and 5. To facilitate randomized impact evaluations of interventions whose effects cannot currently be readily assessed through the existing system of national household surveys.
"

	issues <- "
	Survey district NAMTUMBA does not match a GADM district; adm1 is left missing.
	One household has a blank district name.
	Partial harvests are not used as yield.
	Fertilizer quantities recorded in litres are left missing.
	Fertilizer grades for nitrate, phosphate, potash, and mixed are not stated.
	Plot fertilizer is not split across intercrops.
	Beans species is not named; beans is kept as reported.
	Very small plot areas give extreme yields; kept as reported.
	Fertilizer amount reaches 2059 kg/ha on a small plot; kept as reported.
"

	notes <- "
	No public geovariable file is released with this wave.
	Coordinates are the GADM 4.1 centroid of the mapped district.
	geo_uncertainty is the GADM district radius.
	PALISA and RUKINGIRI are stored as Pallisa and Rukungiri.
	Parish is stored as location from s1aq04a.
	Region codes are 1 Central, 2 Eastern, 3 Northern, 4 Western.
	Section A is the second season of 2018; section B is the first season of 2019.
	Plot area is acres converted with 1 acre = 0.4046863 ha.
	Crop area uses the recorded mixed-stand percent.
	Full-harvest condition rows are summed; partial-harvest quantities are not added.
	Harvest kilograms use quantity times the recorded conversion factor.
	Kilogram unit 1 uses quantity when the factor is missing.
	Sack units 9-12 use 120, 100, 80, and 50 kg when the factor is missing.
	Only fully harvested crops are used as yield.
	Immature harvest rows are not used as yield.
	Planting year 9998 is missing.
	Harvest date uses the harvest end month and year; invalid years are missing.
	Organic and inorganic fertilizer quantities in kilograms are used.
	No inorganic fertilizer is stored as amount 0 and type none.
	MISSING: published coordinates, elevation, other-specify crop name, harvest moisture.
	NOT PROCESSED: seed quantity, labour, sales, livestock, household modules, pesticide quantity.
	NOT PROCESSED: fertilizer quantities in litres and partial-harvest quantities.
	get_metadata returns an empty abstract; the catalog abstract is copied above.
"

	uri <- "doi:10.48529/nqzx-f196"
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
		carob_completion = 65,
		carob_effort = 0
	)

	find1 <- function(name, folder = NULL) {
		hit <- ff[tolower(basename(ff)) == tolower(name)]
		if (!is.null(folder)) {
			hit <- hit[grepl(paste0("[/\\\\]", folder, "[/\\\\]"), hit)]
		}
		# stopifnot(length(hit) == 1)
		hit
	}
	rd <- function(name, folder = NULL) read.csv(find1(name, folder), colClasses = "character", na.strings = c("", "NA"))

	r3a <- rd("agsec3a.csv")
	r3b <- rd("agsec3b.csv")
	r4a <- rd("agsec4a.csv")
	r4b <- rd("agsec4b.csv")
	r5a <- rd("agsec5a.csv")
	r5b <- rd("agsec5b.csv")
	# Agric/gsec1.csv has no district; household geography is in HH/gsec1.csv.
	rh <- rd("gsec1.csv", "HH")

	# stopifnot(!anyDuplicated(rh$hhid))
	# stopifnot(!anyDuplicated(r3a[, c("hhid", "parcelID", "pltid")]))
	# stopifnot(!anyDuplicated(r3b[, c("hhid", "parcelID", "pltid")]))
	# stopifnot(!anyDuplicated(r4a[, c("hhid", "parcelID", "pltid", "cropID")]))
	# stopifnot(!anyDuplicated(r4b[, c("hhid", "parcelID", "pltid", "cropID")]))
	# stopifnot(!anyDuplicated(r5a[, c("hhid", "parcelID", "pltid", "cropID")]))
	# stopifnot(!anyDuplicated(r5b[, c("hhid", "parcelID", "pltid", "cropID")]))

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
	region_map <- c("1" = "Central", "2" = "Eastern", "3" = "Northern", "4" = "Western")
	adm_map <- c(
		"ABIM" = "Kotido", "ADJUMANI" = "Adjumani", "AGAGO" = "Pader", "ALEBTONG" = "Lira",
		"AMOLATAR" = "Lira", "AMUDAT" = "Nakapiripirit", "AMURU" = "Gulu", "APAC" = "Apac",
		"ARUA" = "Arua", "BUDUDA" = "Mbale", "BUGIRI" = "Bugiri", "BUGWERI" = "Iganga",
		"BUHWEJU" = "Bushenyi", "BUIKWE" = "Mukono", "BUKEDEA" = "Kumi", "BUKOMANSIMBI" = "Masaka",
		"BULAMBULI" = "Sironko", "BUNYANGABU" = "Kabarole", "BUSHENYI" = "Bushenyi", "BUSIA" = "Busia",
		"BUTALEJA" = "Tororo", "BUTAMBALA" = "Mpigi", "BUTEBO" = "Pallisa", "BUVUMA" = "Mayuge",
		"BUYENDE" = "Kamuli", "DOKOLO" = "Lira", "GULU" = "Gulu", "HOIMA" = "Hoima",
		"IBANDA" = "Mbarara", "IGANGA" = "Iganga", "ISINGIRO" = "Mbarara", "JINJA" = "Jinja",
		"KAABONG" = "Kotido", "KABALE" = "Kabale", "KABAROLE" = "Kabarole", "KAGADI" = "Kibale",
		"KAKUMIRO" = "Kibale", "KALANGALA" = "Kalangala", "KALIRO" = "Kamuli", "KALUNGU" = "Masaka",
		"KAMPALA" = "Kampala", "KAMULI" = "Kamuli", "KAMWENGE" = "Kamwenge", "KANUNGU" = "Kanungu",
		"KAPCHORWA" = "Kapchorwa", "KAPELEBYONG" = "Katakwi", "KASESE" = "Kasese", "KASSANDA" = "Mubende",
		"KATAKWI" = "Katakwi", "KAYUNGA" = "Kayunga", "KIBAALE" = "Kibale", "KIBOGA" = "Kiboga",
		"KIBUKU" = "Pallisa", "KIKUUBE" = "Hoima", "KIRUHURA" = "Mbarara", "KIRYANDONGO" = "Masindi",
		"KISORO" = "Kisoro", "KITGUM" = "Kitgum", "KOBOKO" = "Arua", "KOLE" = "Apac",
		"KOTIDO" = "Kotido", "KUMI" = "Kumi", "KWANIA" = "Apac", "KWEEN" = "Kapchorwa",
		"KYANKWANZI" = "Kiboga", "KYEGEGWA" = "Kyenjojo", "KYENJOJO" = "Kyenjojo", "KYOTERA" = "Rakai",
		"LAMWO" = "Kitgum", "LIRA" = "Lira", "LUUKA" = "Iganga", "LUWERO" = "Luwero",
		"LWENGO" = "Masaka", "LYANTONDE" = "Rakai", "MANAFWA" = "Mbale", "MARACHA" = "Arua",
		"MASAKA" = "Masaka", "MASINDI" = "Masindi", "MAYUGE" = "Mayuge", "MBALE" = "Mbale",
		"MBARARA" = "Mbarara", "MITOOMA" = "Bushenyi", "MITYANA" = "Mubende", "MOROTO" = "Moroto",
		"MOYO" = "Moyo", "MPIGI" = "Mpigi", "MUBENDE" = "Mubende", "MUKONO" = "Mukono",
		"NABILATUK" = "Nakapiripirit", "NAKAPIRIPIRIT" = "Nakapiripirit", "NAKASEKE" = "Luwero", "NAMAYINGO" = "Bugiri",
		"NAMISINDWA" = "Mbale", "NAMTUMBA" = NA, "NAMUTUMBA" = "Iganga", "NAPAK" = "Moroto",
		"NEBBI" = "Nebbi", "NGORA" = "Kumi", "NTOROKO" = "Bundibugyo", "NTUNGAMO" = "Ntungamo",
		"NWOYA" = "Gulu", "OMORO" = "Gulu", "OTUKE" = "Lira", "OYAM" = "Apac",
		"PADER" = "Pader", "PAKWACH" = "Nebbi", "PALISA" = "Pallisa", "PALLISA" = "Pallisa",
		"RAKAI" = "Rakai", "RUBANDA" = "Kabale", "RUKIGA" = "Kabale", "RUKINGIRI" = "Rukungiri",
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
	ym <- function(month, year, ymin, ymax) {
		month <- num(month)
		year <- num(year)
		out <- rep(NA_character_, length(month))
		ok <- !is.na(year) & year >= ymin & year <= ymax & !is.na(month) & month %in% 1:12
		out[ok] <- sprintf("%d-%02d", year[ok], month[ok])
		out
	}
	crop_rows <- function(r, season, acres, stand, pct, seed, pmonth, pyear) {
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
		py <- num(r[[pyear]])
		py[!is.na(py) & py == 9998] <- NA
		data.frame(
			hhid = r$hhid,
			parcel = r$parcelID,
			plot = r$pltid,
			crop_code = as.character(num(r$cropID)),
			crop = unname(crop_map[as.character(num(r$cropID))]),
			season = season,
			field_size = plot_ha,
			crop_ha = plot_ha * share,
			variety_type = vt,
			planting_date = ym(r[[pmonth]], py, 1980, 2020),
			stringsAsFactors = FALSE
		)
	}
	# Sum the two full-harvest condition rows; partial harvest is not yield.
	harv_rows <- function(r, flag, immature, q1, u1, f1, q2, u2, f2, month, year) {
		kg1 <- harv_kg(r[[q1]], r[[u1]], r[[f1]])
		kg2 <- harv_kg(r[[q2]], r[[u2]], r[[f2]])
		p1 <- num(r[[q1]])
		p2 <- num(r[[q2]])
		bad <- (!is.na(p1) & p1 > 0 & is.na(kg1)) | (!is.na(p2) & p2 > 0 & is.na(kg2))
		prod <- kg1
		prod[is.na(prod)] <- 0
		add <- kg2
		add[is.na(add)] <- 0
		prod <- prod + add
		prod[is.na(kg1) & is.na(kg2)] <- NA
		prod[bad] <- NA
		fl <- num(r[[flag]])
		imm <- num(r[[immature]])
		prod[is.na(fl) | fl != 1] <- NA
		prod[!is.na(imm) & imm == 1] <- NA
		data.frame(
			hhid = r$hhid,
			parcel = r$parcelID,
			plot = r$pltid,
			crop_code = as.character(num(r$cropID)),
			prod_kg = prod,
			harvest_date = ym(r[[month]], r[[year]], 2017, 2020),
			stringsAsFactors = FALSE
		)
	}
	fert_plot <- function(r, om_used, om_unit, om_kg, in_used, in_type, in_unit, in_kg) {
		n <- nrow(r)
		om <- num(r[[om_used]])
		ou <- num(r[[om_unit]])
		iu <- num(r[[in_used]])
		it <- num(r[[in_type]])
		inu <- num(r[[in_unit]])
		OM_used <- rep(NA, n)
		OM_used[!is.na(om) & om == 1] <- TRUE
		OM_used[!is.na(om) & om == 2] <- FALSE
		OM_kg <- num(r[[om_kg]])
		OM_kg[!is.na(om) & om == 2] <- 0
		# Unit 2 is litres; do not convert.
		OM_kg[!is.na(ou) & ou == 2] <- NA
		fert_kg <- num(r[[in_kg]])
		fert_kg[!is.na(inu) & inu == 2] <- NA
		ftype <- rep(NA_character_, n)
		none <- !is.na(iu) & iu == 2
		ftype[none] <- "none"
		fert_kg[none] <- 0
		on <- !is.na(iu) & iu == 1
		lab <- c("1" = "nitrate", "2" = "phosphate", "3" = "potash", "4" = "mixed")
		ftype[on] <- unname(lab[as.character(it[on])])
		data.frame(OM_used = OM_used, OM_kg = OM_kg, fert_kg = fert_kg, fertilizer_type = ftype, stringsAsFactors = FALSE)
	}

	d4a <- crop_rows(r4a, "second", "s4aq07", "s4aq08", "s4aq09", "s4aq13", "s4aq09_1", "s4aq09_2")
	d4b <- crop_rows(r4b, "first", "s4bq07", "s4bq08", "s4bq09", "s4bq13", "s4bq09_1", "s4bq09_2")
	h5a <- harv_rows(r5a, "harvest", "s5aq05_2", "s5aq06a_1", "s5aq06b_1", "s5aq06d_1", "s5aq06a_2", "s5aq06b_2", "s5aq06d_2", "s5aq06f_1", "s5aq06f_1_1")
	h5b <- harv_rows(r5b, "harvest_b", "s5bq05_2", "s5bq06a_1", "s5bq06b_1", "s5bq06d_1", "s5bq06a_2", "s5bq06b_2", "s5bq06d_2", "s5bq06f_1", "s5bq06f_1_1")

	fa <- fert_plot(r3a, "s3aq04", "s3aq04a", "s3aq05", "s3aq13", "s3aq14", "s3aq14a", "s3aq15")
	d3a <- data.frame(hhid = r3a$hhid, parcel = r3a$parcelID, plot = r3a$pltid, fa,
		biocide_used = ifelse(num(r3a$s3aq22) == 1, TRUE, ifelse(num(r3a$s3aq22) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)
	fb <- fert_plot(r3b, "s3bq04", "s3bq04a", "s3bq05", "s3bq13", "s3bq14", "s3bq13a", "s3bq15")
	d3b <- data.frame(hhid = r3b$hhid, parcel = r3b$parcelID, plot = r3b$pltid, fb,
		biocide_used = ifelse(num(r3b$s3bq22) == 1, TRUE, ifelse(num(r3b$s3bq22) == 2, FALSE, NA)),
		stringsAsFactors = FALSE)

	n4a <- nrow(d4a)
	n4b <- nrow(d4b)
	d4a <- merge(d4a, h5a, by = c("hhid", "parcel", "plot", "crop_code"), all.x = TRUE)
	d4b <- merge(d4b, h5b, by = c("hhid", "parcel", "plot", "crop_code"), all.x = TRUE)
	# stopifnot(nrow(d4a) == n4a, nrow(d4b) == n4b)
	d4a <- merge(d4a, d3a, by = c("hhid", "parcel", "plot"), all.x = TRUE)
	d4b <- merge(d4b, d3b, by = c("hhid", "parcel", "plot"), all.x = TRUE)
	# stopifnot(nrow(d4a) == n4a, nrow(d4b) == n4b)
	d <- carobiner::bindr(d4a, d4b)

	dh <- data.frame(
		hhid = rh$hhid,
		survey = toupper(trimws(rh$district)),
		region = unname(region_map[as.character(num(rh$region))]),
		location = carobiner::fix_name(rh$s1aq04a, "title"),
		stringsAsFactors = FALSE
	)
	dh$adm1 <- unname(adm_map[dh$survey])
	gadm_hit <- is.na(dh$adm1) & carobiner::fix_name(dh$survey, "title") %in% gadm$adm1
	dh$adm1[gadm_hit] <- carobiner::fix_name(dh$survey[gadm_hit], "title")
	d <- merge(d, dh, by = "hhid", all.x = TRUE)
	d <- merge(d, gadm, by = "adm1", all.x = TRUE)
	d$longitude <- d$lon
	d$latitude <- d$lat
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- d$rad
	d$geo_source <- NA_character_
	d$geo_source[!is.na(d$lon)] <- "GADM 4.1 district centroid"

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
	d$trial_id <- paste(d$hhid, d$parcel, d$plot, d$season, d$crop_code, sep = "_")
	# stopifnot(!anyDuplicated(d$trial_id))
	d$location[d$location == ""] <- NA

	d$crop_area <- d$crop_ha

	d[c("OM_kg", "crop_code", "crop_ha", "fert_kg", "lat", "lon", "parcel", "plot", "prod_kg", "rad", "survey")] <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

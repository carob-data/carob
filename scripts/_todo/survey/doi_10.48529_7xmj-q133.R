# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: beans/cowpea, pepper small, vegetables, other spices
# yield_part: bolls
# fertilizer_type: NPK, other inorganic fertilizer, SSP
# irrigation_method: divert, bucket, hand pump, treadle pump, motor pump, gravity, shadouf, sprinkler, other

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
Nigeria - General Household Survey, Panel  2015-2016, Wave 3

The Nigerian General Household Survey (GHS) is implemented in collaboration with the World Bank Living Standards Measurement Study (LSMS) team as part of the Integrated Surveys on Agriculture (ISA) program and was revised in 2010 to include a panel component (GHS-Panel). The objectives of the GHS-Panel include the development of an innovative model for collecting agricultural data, inter-institutional collaboration, and comprehensive analysis of welfare indicators and socio-economic characteristics. The GHS-Panel is a nationally representative survey of 5,000 households, which are also representative of the geopolitical zones (at both the urban and rural level). The households included in the GHS-Panel are a sub-sample of the overall GHS sample households. GHS-Panel households were visited twice: first after the planting season (post-planting) between August and October and second after the harvest season (post-harvest) between February and April. All households were visited twice regardless of whether they participated in agricultural activities. Some important factors such as labour, food consumption, and expenditures were collected during both visits.
"

	issues <- "
	BEANS/COWPEA is kept as beans/cowpea; the questionnaire does not separate the crops.
	MILLET/MAIWA is kept as millet/maiwa; the questionnaire does not name the species.
	NPK and other inorganic fertilizer grades are not stated, except SSP and 20,10,10.
	The 20,10,10 grade does not say whether P and K are oxides.
	One purchased fertilizer type code is 3 and the other-specify text is blank.
	One other-inorganic purchase is recorded as compost.
	Shelled and unshelled harvests are mixed; yield is not adjusted.
	The crop list names code 1020 CASSAVA OLD; stored as cassava.
	Planting and harvest crop codes disagree on some crop ids; those harvests are not matched.
	Very small GPS areas give extreme yields; kept as reported.
"

	notes <- "
	Plot elevation takes precedence over household elevation where available.
	Public coordinates are offset EA averages, up to 2 km urban and 10 km rural.
	Tracked households more than 5 km from the original location get a new offset.
	Plot area uses GPS square metres, otherwise farmer acres, hectares, or square metres.
	Heap, ridge, stand, and plot areas are not converted.
	Crop area uses the planted acres, hectares, or square metres.
	Harvest kilograms use grams and zone conversion factors for mass units.
	Litre, centilitre, and jerry-can harvests are not stored as kilograms.
	A completed harvest is stored as yield; an unfinished harvest plus the expected remainder is stored as expected_yield.
	Tree harvest on the planting file is used only when the harvest file has no row for that crop id.
	Harvest month and year are stored as harvest_date when both are reported.
	Cocoyam is stored as taro; yellow yam is stored as guinea yam.
	Sweet pepper is stored as bell pepper; chilli is stored as chili pepper.
	Urea kilograms use grade 46-0-0; SSP uses the carob SSP grade.
	Fertilizer grams are converted to kilograms; litre fertilizer quantities are not stored as kilograms.
	Leftover, e-wallet, free, and purchased inorganic quantities are added; the recorded amounts differ when sources overlap.
	Organic fertilizer quantity uses kilograms or grams and is stored as OM_amount.
	FCT is stored as GADM adm1 Federal Capital Territory.
	Planting and harvest rows are joined on household, plot, and crop id when the mapped crop agrees.
	Unmatched harvest rows are kept; fallow names are dropped.
	Planting years outside 2014-2016 are set to missing.
	MISSING: harvest moisture, seed type.
	NOT PROCESSED: litre and jerry-can harvests, seed quantity, labour, sales, storage, livestock.
	NOT PROCESSED: heap, ridge, stand, and plot crop areas.
"

	uri <- "doi:10.48529/7xmj-q133"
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
		data_citation = "National Bureau of Statistics. Nigeria - General Household Survey, Panel 2015-2016, Wave 3. World Bank. https://doi.org/10.48529/7xmj-q133"
	)

	fp <- ff[tolower(basename(ff)) == "sect11a1_plantingw3.csv"]
	fc <- ff[tolower(basename(ff)) == "sect11f_plantingw3.csv"]
	fi <- ff[tolower(basename(ff)) == "sect11b1_plantingw3.csv"]
	fb <- ff[tolower(basename(ff)) == "secta11c2_harvestw3.csv"]
	fd <- ff[tolower(basename(ff)) == "secta11d_harvestw3.csv"]
	fh <- ff[tolower(basename(ff)) == "secta3i_harvestw3.csv"]
	fplotgeo <- ff[tolower(basename(ff)) == "nga_plotgeovariables_y3.csv"]
	fg <- ff[tolower(basename(ff)) == "nga_householdgeovars_y3.csv"]
	fk <- ff[tolower(basename(ff)) == "ag_conv_w3.csv"]

	rp <- read.csv(fp, stringsAsFactors = FALSE, colClasses = "character")
	rc <- read.csv(fc, stringsAsFactors = FALSE, colClasses = "character")
	ri <- read.csv(fi, stringsAsFactors = FALSE, colClasses = "character")
	rb <- read.csv(fb, stringsAsFactors = FALSE, colClasses = "character")
	rd <- read.csv(fd, stringsAsFactors = FALSE, colClasses = "character")
	rh <- read.csv(fh, stringsAsFactors = FALSE, colClasses = "character")
	rg <- read.csv(fg, stringsAsFactors = FALSE, colClasses = "character")
	rk <- read.csv(fk, stringsAsFactors = FALSE, colClasses = "character")

	num <- function(x) {
		x <- trimws(x)
		x[x == ""] <- NA
		as.numeric(x)
	}
	ym <- function(year, month, y0, y1) {
		out <- rep(NA_character_, length(year))
		ok <- !is.na(year) & !is.na(month) & month %in% 1:12 & year >= y0 & year <= y1
		out[ok] <- sprintf("%d-%02d", year[ok], month[ok])
		out
	}
	area_ha <- function(qty, unit) {
		ha <- rep(NA_real_, length(qty))
		ha[!is.na(unit) & unit == 5] <- qty[!is.na(unit) & unit == 5] * 0.4046863
		ha[!is.na(unit) & unit == 6] <- qty[!is.na(unit) & unit == 6]
		ha[!is.na(unit) & unit == 7] <- qty[!is.na(unit) & unit == 7] / 10000
		ha[!is.na(ha) & ha <= 0] <- NA
		ha
	}
	# Mass units only. Litre, centilitre, and jerry-can factors are litres.
	to_kg <- function(crop, unit, qty, zone) {
		out <- rep(NA_real_, length(qty))
		u <- num(unit)
		q <- num(qty)
		out[!is.na(u) & u == 1] <- q[!is.na(u) & u == 1]
		out[!is.na(u) & u == 2] <- q[!is.na(u) & u == 2] / 1000
		liquid <- !is.na(u) & u %in% c(3, 4, 190, 191, 192)
		key <- paste(num(rk$crop_cd), num(rk$unit_cd))
		i <- match(paste(num(crop), u), key)
		cf <- num(rk$conv_national)[i]
		z <- num(zone)
		cf[z == 1] <- num(rk$conv_NC_1)[i[z == 1]]
		cf[z == 2] <- num(rk$conv_NE_2)[i[z == 2]]
		cf[z == 3] <- num(rk$conv_NW_3)[i[z == 3]]
		cf[z == 4] <- num(rk$conv_SE_4)[i[z == 4]]
		cf[z == 5] <- num(rk$conv_SS_5)[i[z == 5]]
		cf[z == 6] <- num(rk$conv_SW_6)[i[z == 6]]
		use <- !is.na(u) & u >= 10 & !liquid & !is.na(cf)
		out[use] <- q[use] * cf[use]
		out
	}

	gps_ha <- num(rp$s11aq4c) / 10000
	gps_ha[is.na(gps_ha) | gps_ha <= 0] <- NA
	farm_ha <- area_ha(num(rp$s11aq4a), num(rp$s11aq4b))
	plot_ha <- gps_ha
	plot_ha[is.na(plot_ha)] <- farm_ha[is.na(plot_ha)]
	dp <- data.frame(
		hhid = rp$hhid,
		plotid = rp$plotid,
		field_size = plot_ha,
		adm1_code = num(rp$state),
		urban = rp$sector == "1",
		zone = rp$zone,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dp[, c("hhid", "plotid")]))

	meth <- rep(NA_character_, nrow(ri))
	imap <- c("1" = "divert", "2" = "bucket", "3" = "hand pump", "4" = "treadle pump", "5" = "motor pump", "6" = "gravity", "7" = "shadouf", "8" = "sprinkler", "9" = "other")
	add_m <- function(code) {
		name <- unname(imap[code])
		i <- !is.na(name)
		dup <- i & !is.na(meth) & vapply(seq_along(meth), function(j) name[j] %in% strsplit(meth[j], "; ", fixed = TRUE)[[1]], logical(1))
		i <- i & !dup
		meth[i] <<- ifelse(is.na(meth[i]), name[i], paste(meth[i], name[i], sep = "; "))
	}
	add_m(ri$s11b1q41a)
	add_m(ri$s11b1q41b)
	src <- rep(NA_character_, nrow(ri))
	src[ri$s11b1q40 == "1" | ri$s11b1q40 == "2"] <- "groundwater"
	src[ri$s11b1q40 == "3"] <- "lake"
	src[ri$s11b1q40 == "4"] <- "pond"
	src[ri$s11b1q40 == "5"] <- "river"
	src[ri$s11b1q40 == "6"] <- "unknown"
	di <- data.frame(
		hhid = ri$hhid,
		plotid = ri$plotid,
		irrigated = ifelse(ri$s11b1q39 == "1", TRUE, ifelse(ri$s11b1q39 == "2", FALSE, NA)),
		irrigation_source = src,
		irrigation_method = meth,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(di[, c("hhid", "plotid")]))

	bioc <- rep(NA, nrow(rb))
	bioc[rb$s11c2q1 == "1" | rb$s11c2q10 == "1"] <- TRUE
	bioc[rb$s11c2q1 == "2" & rb$s11c2q10 == "2"] <- FALSE
	db <- data.frame(hhid = rb$hhid, plotid = rb$plotid, biocide_used = bioc, stringsAsFactors = FALSE)
	# stopifnot(!anyDuplicated(db[, c("hhid", "plotid")]))

	fert_kg <- function(qty, unit) {
		q <- num(qty)
		u <- num(unit)
		kg <- rep(NA_real_, length(q))
		kg[!is.na(u) & u == 1] <- q[!is.na(u) & u == 1]
		kg[!is.na(u) & u == 2] <- q[!is.na(u) & u == 2] / 1000
		kg
	}
	ssp_txt <- function(x) grepl("ssp|super.?phos", x, ignore.case = TRUE)
	src_on <- list(rd$s11dq2 == "1", rd$s11dq5a == "1", rd$sect11dq6 == "1", rd$s11dq12 == "1", rd$s11dq24 == "1")
	src_type <- list(rd$s11dq3, rd$s11dq5b, rd$sect11dq7, rd$s11dq15, rd$s11dq27)
	src_os <- list(rd$s11dq3_os, rd$s11dq5_os, rep("", nrow(rd)), rd$s11dq15_os, rep("", nrow(rd)))
	src_qty <- list(fert_kg(rd$s11dq4a, rd$s11dq4b), fert_kg(rd$s11dq5c1, rd$s11dq5c2), fert_kg(rd$sect11dq8a, rd$sect11dq8b), fert_kg(rd$s11dq16a, rd$s11dq16b), fert_kg(rd$s11dq28a, rd$s11dq28b))
	src_unit <- list(rd$s11dq4b, rd$s11dq5c2, rd$sect11dq8b, rd$s11dq16b, rd$s11dq28b)
	urea <- npk <- oth <- ssp <- rep(0, nrow(rd))
	miss_qty <- litre <- bad_type <- rep(FALSE, nrow(rd))
	for (k in 1:5) {
		on <- src_on[[k]] %in% TRUE
		typ <- src_type[[k]]
		qty <- src_qty[[k]]
		unit <- num(src_unit[[k]])
		is_ssp <- on & typ == "4" & ssp_txt(src_os[[k]])
		urea[on & typ == "2" & !is.na(qty)] <- urea[on & typ == "2" & !is.na(qty)] + qty[on & typ == "2" & !is.na(qty)]
		npk[on & typ == "1" & !is.na(qty)] <- npk[on & typ == "1" & !is.na(qty)] + qty[on & typ == "1" & !is.na(qty)]
		ssp[is_ssp & !is.na(qty)] <- ssp[is_ssp & !is.na(qty)] + qty[is_ssp & !is.na(qty)]
		oth[on & typ == "4" & !is_ssp & !is.na(qty)] <- oth[on & typ == "4" & !is_ssp & !is.na(qty)] + qty[on & typ == "4" & !is_ssp & !is.na(qty)]
		miss_qty <- miss_qty | (on & (is.na(qty) | typ == "" | is.na(typ)))
		litre <- litre | (on & !is.na(unit) & unit %in% c(3, 4))
		bad_type <- bad_type | (on & !is.na(typ) & typ != "" & !typ %in% c("1", "2", "4"))
	}
	used_inorg <- rd$s11dq1a == "1"
	none <- rd$s11dq1 == "2"
	org_only <- rd$s11dq1 == "1" & rd$s11dq1a == "2"
	amt <- urea + npk + oth + ssp
	amt[miss_qty | litre | bad_type | (used_inorg & amt == 0)] <- NA
	amt[none | org_only] <- 0
	lab <- rep(NA_character_, nrow(rd))
	add_f <- function(flag, name) {
		i <- flag %in% TRUE
		lab[i] <<- ifelse(is.na(lab[i]), name, paste(lab[i], name, sep = "; "))
	}
	any_type <- function(code) {
		Reduce(`|`, lapply(seq_along(src_type), function(k) src_on[[k]] %in% TRUE & !is.na(src_type[[k]]) & src_type[[k]] == code))
	}
	any_ssp <- Reduce(`|`, lapply(seq_along(src_type), function(k) src_on[[k]] %in% TRUE & src_type[[k]] == "4" & ssp_txt(src_os[[k]])))
	add_f(any_type("1"), "NPK")
	add_f(any_type("2"), "urea")
	add_f(any_ssp, "SSP")
	add_f(any_type("4") & !any_ssp, "other inorganic fertilizer")
	lab[none | org_only] <- "none"
	n_kg <- urea * 0.46
	p_kg <- ssp * 0.0874
	k_kg <- rep(0, nrow(rd))
	s_kg <- ssp * 0.12
	unknown_grade <- any_type("1") | (any_type("4") & !any_ssp) | miss_qty | litre | bad_type
	n_kg[unknown_grade] <- NA
	p_kg[unknown_grade] <- NA
	k_kg[unknown_grade] <- NA
	s_kg[unknown_grade] <- NA
	n_kg[none | org_only] <- 0
	p_kg[none | org_only] <- 0
	k_kg[none | org_only] <- 0
	s_kg[none | org_only] <- 0
	om_kg <- fert_kg(rd$s11dq37a, rd$s11dq37b)
	om_kg[rd$s11dq36 != "1"] <- NA
	om_kg[none] <- 0
	dfert <- data.frame(
		hhid = rd$hhid,
		plotid = rd$plotid,
		fertilizer_amount_kg = amt,
		N_kg = n_kg,
		P_kg = p_kg,
		K_kg = k_kg,
		S_kg = s_kg,
		fertilizer_type = lab,
		OM_used = ifelse(rd$s11dq36 == "1", TRUE, ifelse(rd$s11dq36 == "2" | none, FALSE, NA)),
		OM_kg = om_kg,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dfert[, c("hhid", "plotid")]))

	crop_key <- data.frame(
		code = c("1010", "1020", "1040", "1050", "1051", "1052", "1053", "1060", "1061", "1062", "1070", "1080", "1081", "1082", "1083", "1090", "1091", "1092", "1093", "1100", "1110", "1111", "1112", "1120", "1121", "1122", "1123", "1124", "2010", "2020", "2030", "2040", "2050", "2060", "2070", "2071", "2080", "2090", "2100", "2101", "2102", "2103", "2110", "2120", "2130", "2140", "2141", "2142", "2143", "2150", "2160", "2170", "2180", "2181", "2190", "2191", "2192", "2193", "2194", "2195", "2200", "2210", "2220", "2230", "2240", "2250", "2260", "2270", "2280", "2290", "2291", "3010", "3020", "3021", "3022", "3030", "3040", "3041", "3042", "3050", "3060", "3061", "3062", "3070", "3080", "3090", "3100", "3110", "3111", "3112", "3113", "3120", "3130", "3140", "3150", "3160", "3170", "3180", "3181", "3182", "3183", "3184", "3190", "3200", "3210", "3220", "3221", "3230", "3231", "3232", "3240", "3250", "3260", "9999"),
		crop = c("beans/cowpea", "cassava", "taro", "cotton", "cotton", "cotton", "cotton", "groundnut", "groundnut", "groundnut", "sorghum", "maize", "maize", "maize", "maize", "melon", "melon", "melon", "watermelon", "millet/maiwa", "rice", "rice", "rice", "yam", "yam", "guinea yam", "water yam", "three leaved yam", "acha", "bambara groundnut", "banana", "sesame", "carrot", "cucumber", "cabbage", "lettuce", "garden egg", "garlic", "ginger", "ginger", "ginger", "other spices", "gum arabic", "okra", "onion", "pepper", "bell pepper", "pepper small", "atare", "pigeon pea", "pineapple", "plantain", "potato", "sweetpotato", "pumpkin", "pumpkin leaves", "pumpkin", "pumpkin", "vegetables", "kuka", "rizga", "shea nut", "soybean", "sugarcane", "tea", "tobacco", "tomato", "walnut", "wheat", "zobo", "zobo", "apple", "cashew", "cashew", "cashew", "chili pepper", "cocoa", "cocoa", "cocoa", "coconut", "coffee", "coffee", "coffee", "date palm", "grapefruit", "guava", "jute", "kolanut", "kolanut", "kolanut", "bitter kola", "lemon", "lime", "african locust bean", "tangerine", "mango", "orange", "oil palm", "oil palm", "oil palm", "oil palm", "oil palm", "agbono", "oil bean", "papaya", "pear", "avocado", "rubber", "rubber", "rubber", "cherry", "eru", "iyere", "other"),
		yield_part = c("seed", "roots", "roots", "bolls", "bolls", "bolls", "seed", "seed", "seed", "seed", "grain", "grain", "grain", "grain", "grain", NA, NA, NA, "fruit", "grain", "grain", "grain", "grain", "tubers", "tubers", "tubers", "tubers", "tubers", "grain", "seed", "fruit", "seed", "roots", "fruit", "leaves", "leaves", "fruit", "bulbs", "rhizome", "rhizome", "rhizome", NA, NA, "fruit", "bulbs", "fruit", "fruit", "fruit", NA, "seed", "fruit", "fruit", "tubers", "roots", "fruit", "leaves", "fruit", "seed", "leaves", "leaves", NA, "seed", "seed", "stems", "leaves", "leaves", "fruit", "seed", "grain", NA, NA, "fruit", "seed", "fruit", "seed", "fruit", "seed", "fruit", "seed", "fruit", "seed", "seed", "seed", "fruit", "fruit", "fruit", "stems", "seed", "seed", "seed", "seed", "fruit", "fruit", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "seed", NA, "seed", "fruit", "fruit", "fruit", NA, NA, NA, "fruit", NA, NA, NA),
		stringsAsFactors = FALSE
	)
	map_crop <- function(code, name) {
		crop <- crop_key$crop[match(code, crop_key$code)]
		part <- crop_key$yield_part[match(code, crop_key$code)]
		other <- code == "9999" & !is.na(name) & name != ""
		crop[other] <- tolower(trimws(name[other]))
		data.frame(crop = crop, yield_part = part, stringsAsFactors = FALSE)
	}

	pc <- map_crop(rc$cropcode, rc$cropname)
	dcrop <- data.frame(
		hhid = rc$hhid,
		plotid = rc$plotid,
		cropid = rc$cropid,
		cropcode = rc$cropcode,
		crop_name = rc$cropname,
		crop_p = pc$crop,
		crop_area = area_ha(num(rc$s11fq1a), num(rc$s11fq1b)),
		planting_date = ym(num(rc$s11fq3b), num(rc$s11fq3a), 2014, 2016),
		tree_kg = to_kg(rc$cropcode, rc$s11fq11b, rc$s11fq11a, rc$zone),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dcrop[, c("hhid", "plotid", "cropid")]))
	dcrop <- dcrop[is.na(dcrop$crop_name) | !grepl("fall+ow", tolower(dcrop$crop_name)), ]

	got <- to_kg(rh$cropcode, rh$sa3iq6ii, rh$sa3iq6i, rh$zone)
	more <- to_kg(rh$cropcode, rh$sa3iq6d2, rh$sa3iq6d1, rh$zone)
	prod <- got
	expd <- rep(NA_real_, nrow(rh))
	done <- rh$sa3iq6b == "1"
	open <- rh$sa3iq6b == "2"
	prod[!done] <- NA
	expd[open & !is.na(got) & !is.na(more)] <- got[open & !is.na(got) & !is.na(more)] + more[open & !is.na(got) & !is.na(more)]
	prod[rh$sa3iq3 == "2"] <- NA
	expd[rh$sa3iq3 == "2"] <- NA
	hc <- map_crop(rh$cropcode, rh$cropname)
	dharv <- data.frame(
		hhid = rh$hhid,
		plotid = rh$plotid,
		cropid = rh$cropid,
		cropcode_h = rh$cropcode,
		crop_name_h = rh$cropname,
		crop_h = hc$crop,
		adm1_code_h = num(rh$state),
		urban_h = rh$sector == "1",
		prod_kg = prod,
		exp_kg = expd,
		harvest_date = ym(num(rh$sa3iq6c2), num(rh$sa3iq6c1), 2015, 2016),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dharv[, c("hhid", "plotid", "cropid")]))
	dharv <- dharv[is.na(dharv$crop_name_h) | !grepl("fall+ow", tolower(dharv$crop_name_h)), ]

	d <- merge(dcrop, dharv, by = c("hhid", "plotid", "cropid"), all = TRUE)
	# Tree harvest on the planting file fills crop ids that the harvest file does not contain.
	tree_only <- is.na(d$prod_kg) & is.na(d$exp_kg) & !is.na(d$tree_kg) & is.na(d$cropcode_h)
	d$prod_kg[tree_only] <- d$tree_kg[tree_only]
	both <- !is.na(d$crop_p) & !is.na(d$crop_h)
	disagree <- both & d$crop_p != d$crop_h
	extra <- d[disagree, ]
	d$prod_kg[disagree] <- NA
	d$exp_kg[disagree] <- NA
	d$harvest_date[disagree] <- NA
	d$cropcode_h[disagree] <- NA
	d$crop_name_h[disagree] <- NA
	d$crop_h[disagree] <- NA
	extra$cropcode <- extra$cropcode_h
	extra$crop_name <- extra$crop_name_h
	extra$crop_p <- extra$crop_h
	extra$crop_area <- NA_real_
	extra$planting_date <- NA_character_
	extra$cropid <- paste(extra$cropid, "h", sep = "_")
	d <- rbind(d, extra[, names(d)])

	d <- merge(d, dp, by = c("hhid", "plotid"), all.x = TRUE)
	d <- merge(d, di, by = c("hhid", "plotid"), all.x = TRUE)
	d <- merge(d, db, by = c("hhid", "plotid"), all.x = TRUE)
	d <- merge(d, dfert, by = c("hhid", "plotid"), all.x = TRUE)
	rplotgeo <- read.csv(fplotgeo)
	dgeo <- data.frame(
		hhid = rg$hhid,
		longitude = num(rg$LON_DD_MOD),
		latitude = num(rg$LAT_DD_MOD),
		elevation = num(rg$srtm_nga),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dgeo$hhid))
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)

	# Use plot elevation where the released plot geovariables provide it.
	dplotgeo <- data.frame(
		hhid = rplotgeo$hhid,
		plotid = rplotgeo$plotid,
		plot_elevation = rplotgeo$srtm_nga
	)
	# stopifnot(!anyDuplicated(dplotgeo[, c("hhid", "plotid")]))
	d <- merge(d, dplotgeo, by = c("hhid", "plotid"), all.x = TRUE)
	d$elevation[!is.na(d$plot_elevation)] <- d$plot_elevation[!is.na(d$plot_elevation)]

	d$crop <- d$crop_p
	d$crop[is.na(d$crop)] <- d$crop_h[is.na(d$crop)]
	d$yield_part <- crop_key$yield_part[match(ifelse(!is.na(d$cropcode) & d$cropcode != "", d$cropcode, d$cropcode_h), crop_key$code)]
	miss <- is.na(d$crop) & !is.na(d$crop_name) & d$crop_name != ""
	d$crop[miss] <- tolower(d$crop_name[miss])

	d$yield <- d$prod_kg / d$crop_area
	d$expected_yield <- d$exp_kg / d$crop_area
	d$fertilizer_amount <- d$fertilizer_amount_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size
	d$OM_amount <- d$OM_kg / d$field_size
	d$adm1_code[is.na(d$adm1_code)] <- d$adm1_code_h[is.na(d$adm1_code)]
	d$urban[is.na(d$urban)] <- d$urban_h[is.na(d$urban)]
	adm <- c("Abia", "Adamawa", "Akwa Ibom", "Anambra", "Bauchi", "Bayelsa", "Benue", "Borno", "Cross River", "Delta", "Ebonyi", "Edo", "Ekiti", "Enugu", "Gombe", "Imo", "Jigawa", "Kaduna", "Kano", "Katsina", "Kebbi", "Kogi", "Kwara", "Lagos", "Nasarawa", "Niger", "Ogun", "Ondo", "Osun", "Oyo", "Plateau", "Rivers", "Sokoto", "Taraba", "Yobe", "Zamfara", "Federal Capital Territory")
	d$adm1 <- adm[d$adm1_code]
	d$country <- "Nigeria"
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_uncertainty <- ifelse(d$geo_from_source, ifelse(d$urban %in% TRUE, 2000, 10000), NA)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- as.character(d$plotid)
	d$field_id <- d$plot_id
	d$intercropped <- FALSE
	# Harmonize documented spelling variants and local crop names.
	# Reference: https://github.com/controvoc/terminag
	crop_alias <- c(
		"acha" = "fonio", "agbono" = "african mango", "rizga" = "livingstone potato",
		"eru" = "african jointfir", "kuka" = "baobab", "water yam" = "purple yam"
	)
	alias <- match(d$crop, names(crop_alias))
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://artsandculture.google.com/story/TQXx5SqM6ABELg
	# https://oar.icrisat.org/1905/1/ISMN41_59-62_2000.pdf
	# https://www.databank.naro.go.ug/download.php?id=1021&type=publication
	crop_translation <- c(
		"garden egg" = "african eggplant",
		"kolanut" = "kola nut",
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
	d$trial_id <- make.unique(paste(d$hhid, d$plot_id, d$cropid, d$crop, sep = "_"))

	d[c("K_kg", "N_kg", "OM_kg", "P_kg", "S_kg", "adm1_code", "adm1_code_h", "crop_h", "crop_name", "crop_name_h", "crop_p", "cropcode", "cropcode_h", "cropid", "exp_kg", "fertilizer_amount_kg", "plot_elevation", "plotid", "prod_kg", "tree_kg", "urban", "urban_h", "zone")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

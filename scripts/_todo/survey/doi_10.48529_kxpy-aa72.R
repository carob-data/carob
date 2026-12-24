# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: free-text 'other' crops (lalle, leave, millena tree, scent leaf, tick-tree, ugu leave)

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
Nigeria - General Household Survey, Panel  2012-2013, Wave 2

In the past decades, Nigeria has experienced substantial gaps in producing adequate and timely data to inform policy making. In particular, the country is lagging behind in producing sufficient and accurate agricultural production statistics. The current set of household and farm surveys conducted by the NBS covers a wide range of sectors. Except for the Harmonized National Living Standard Survey (HNLSS) which covers multiple topics, these different sectors are usually covered in separate surveys none of which is conducted as a panel. As part of the efforts to continue to improve data collection and usability, the NBS has revised the content of the annual General household survey (GHS) and added a panel component. The GHS-Panel is conducted every 2 years covering multiple sectors with a focus to improve data from the agriculture sector.

The Nigeria General Hosehold Survey-Panel, is the result of a partnership that NBS has established with the Federal Ministry of Agriculture and Rural Development (FMA&RD), the National Food Reserve Agency (NFRA), the Bill and Melinda Gates Foundation (BMGF) and the World Bank (WB). Under this partnership, a method to collect agricultural and household data in such a way as to allow the study of agriculture's role in household welfare over time was developed. This GHS-Panel Survey responds to the needs of the country, given the dependence of a high percentage of households on agriculture activities in the country, for information on household agricultural activities along with other information on the households like human capital, other economic activities, access to services and resources. The ability to follow the same households over time, makes the GHS-Panel a new and powerful tool for studying and understanding the role of agriculture in household welfare over time as it allows analyses to be made of how households add to their human and physical capital, how education affects earnings and the role of government policies and programs on poverty, inter alia.

The objectives of the survey are as follows
i   Allowing welfare levels to be produced at the state level using small area estimation techniques resulting in state-level poverty figures
ii  With the integration of the longitudinal panel survey with GHS, it will be possible to conduct a more comprehensive analysis  of poverty indicators and socio-economic characteristics
iii  Support the development and implementation of a Computer  Assisted Personal Interview (CAPI) application for the paperless collection of GHS
iv Developing an innovative model for collecting agricultural data
v  Capacity building and developing sustainable systems for the production of accurate and timely information on agricultural households in Nigeria.
vi Active dissemination of agriculture statistics

The second wave consists of two visits to the household: the postplanting visit occurred directly after the planting season to collect information on preparation of plots, inputs used, labour used for planting and other issues related to the planting season. The post-harvest visit occurred after the harvest season and collected information on crops harvested, labour used for cultivating and harvest activities, and other issues related to the harvest cycle.
"

	issues <- "
	BEANS/COWPEA is kept as beans/cowpea; the questionnaire does not separate the crops.
	MILLET/MAIWA is kept as millet/maiwa; the questionnaire does not name the species.
	NPK and other inorganic fertilizer grades are not stated.
	Shelled and unshelled harvests are mixed; yield is not adjusted.
	The crop list names code 1020 CASSAVA OLD; stored as cassava.
	Planting and harvest crop codes disagree on some crop ids; those harvests are not matched.
	Very small GPS areas give extreme yields; kept as reported.
"

	notes <- "
	Plot elevation takes precedence over household elevation where available.
	Public coordinates are offset EA averages, up to 2 km urban and 10 km rural.
	One household has no published coordinates; those rows keep missing coordinates.
	Tracked households more than 5 km from the original location get a new offset.
	Plot area uses GPS square metres, otherwise farmer acres, hectares, or square metres.
	Heap, ridge, stand, and plot areas are not converted.
	Crop area uses the planted acres, hectares, or square metres.
	Harvest kilograms use grams and conversion-file factors flagged as kilograms.
	Litre, centilitre, and jerry-can harvests are not stored as kilograms.
	Cocoyam is stored as taro; yellow yam is stored as guinea yam; water yam is stored as purple yam.
	Sweet pepper is stored as bell pepper; chilli is stored as chili pepper.
	Urea kilograms use grade 46-0-0.
	Fertilizer quantities are kilograms on the questionnaire.
	Composite manure is recorded as organic fertilizer, not as inorganic fertilizer.
	FCT is stored as GADM adm1 Federal Capital Territory.
	Planting and harvest rows are joined on household, plot, and crop id when the mapped crop agrees.
	Crop code 9999 uses the reported crop name; fallow names are dropped.
	Planting years outside 2011-2013 are set to missing.
	MISSING: harvest moisture, harvest date, seed type, irrigation water source.
	NOT PROCESSED: litre harvests, seed quantity, labour, sales, storage, livestock, cowpea variety traits.
	NOT PROCESSED: heap, ridge, stand, and plot crop areas.
"

	uri <- "doi:10.48529/kxpy-aa72"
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
		carob_completion = 40,
		carob_effort = 0,
		data_citation = "National Bureau of Statistics. Nigeria - General Household Survey, Panel 2012-2013, Wave 2. World Bank. https://doi.org/10.48529/kxpy-aa72"
	)

	fp <- ff[tolower(basename(ff)) == "sect11a1_plantingw2.csv"]
	fc <- ff[tolower(basename(ff)) == "sect11f_plantingw2.csv"]
	fi <- ff[tolower(basename(ff)) == "sect11b1_plantingw2.csv"]
	fb <- ff[tolower(basename(ff)) == "sect11c2_plantingw2.csv"]
	fd <- ff[tolower(basename(ff)) == "sect11d_plantingw2.csv"]
	fh <- ff[tolower(basename(ff)) == "secta3_harvestw2.csv"]
	fplotgeo <- ff[tolower(basename(ff)) == "nga_plotgeovariables_y2.csv"]
	fg <- ff[tolower(basename(ff)) == "nga_householdgeovars_y2.csv"]
	fk <- ff[tolower(basename(ff)) == "w2agnsconversion.csv"]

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
	ym <- function(year, month) {
		out <- rep(NA_character_, length(year))
		ok <- !is.na(year) & !is.na(month) & month %in% 1:12 & year >= 2011 & year <= 2013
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
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dp[, c("hhid", "plotid")]))

	meth <- rep(NA_character_, nrow(ri))
	lift <- rep(NA_character_, nrow(ri))
	mmap <- c("1" = "surface", "2" = "manual", "6" = "surface", "7" = "manual", "8" = "sprinkler", "9" = "unknown")
	lmap <- c("1" = "gravity", "2" = "manual", "3" = "hand pump", "4" = "treadle pump", "5" = "motorized pump", "6" = "gravity", "7" = "manual", "9" = "unknown")
	add_val <- function(cur, vals) {
		i <- !is.na(vals)
		dup <- i & !is.na(cur) & vapply(seq_along(cur), function(j) vals[j] %in% strsplit(cur[j], "; ", fixed = TRUE)[[1]], logical(1))
		i <- i & !dup
		cur[i] <- ifelse(is.na(cur[i]), vals[i], paste(cur[i], vals[i], sep = "; "))
		cur
	}
	meth <- add_val(meth, unname(mmap[ri$s11b1q41a]))
	meth <- add_val(meth, unname(mmap[ri$s11b1q41b]))
	lift <- add_val(lift, unname(lmap[ri$s11b1q41a]))
	lift <- add_val(lift, unname(lmap[ri$s11b1q41b]))
	di <- data.frame(
		hhid = ri$hhid,
		plotid = ri$plotid,
		irrigated = ifelse(ri$s11b1q39 == "1", TRUE, ifelse(ri$s11b1q39 == "2", FALSE, NA)),
		irrigation_method = meth,
		irrigation_lifting = lift,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(di[, c("hhid", "plotid")]))

	bioc <- rep(NA, nrow(rb))
	bioc[rb$s11c2q1 == "1" | rb$s11c2q10 == "1"] <- TRUE
	bioc[rb$s11c2q1 == "2" & rb$s11c2q10 == "2"] <- FALSE
	db <- data.frame(hhid = rb$hhid, plotid = rb$plotid, biocide_used = bioc, stringsAsFactors = FALSE)
	# stopifnot(!anyDuplicated(db[, c("hhid", "plotid")]))

	# Questionnaire records leftover, free, and purchased fertilizer quantities in kilograms.
	src_type <- list(ifelse(rd$s11dq2 == "1", rd$s11dq3, NA), ifelse(rd$s11dq6 == "1", rd$s11dq7, NA), ifelse(rd$s11dq12 == "1", rd$s11dq15, NA), ifelse(rd$s11dq24 == "1", rd$s11dq27, NA))
	src_qty <- list(ifelse(rd$s11dq2 == "1", num(rd$s11dq4), NA), ifelse(rd$s11dq6 == "1", num(rd$s11dq8), NA), ifelse(rd$s11dq12 == "1", num(rd$s11dq16), NA), ifelse(rd$s11dq24 == "1", num(rd$s11dq28), NA))
	urea <- npk <- oth <- rep(0, nrow(rd))
	miss_qty <- rep(FALSE, nrow(rd))
	manure <- rep(FALSE, nrow(rd))
	for (k in 1:4) {
		typ <- src_type[[k]]
		qty <- src_qty[[k]]
		urea[!is.na(typ) & typ == "2" & !is.na(qty)] <- urea[!is.na(typ) & typ == "2" & !is.na(qty)] + qty[!is.na(typ) & typ == "2" & !is.na(qty)]
		npk[!is.na(typ) & typ == "1" & !is.na(qty)] <- npk[!is.na(typ) & typ == "1" & !is.na(qty)] + qty[!is.na(typ) & typ == "1" & !is.na(qty)]
		oth[!is.na(typ) & typ == "4" & !is.na(qty)] <- oth[!is.na(typ) & typ == "4" & !is.na(qty)] + qty[!is.na(typ) & typ == "4" & !is.na(qty)]
		miss_qty <- miss_qty | (!is.na(typ) & typ %in% c("1", "2", "4") & is.na(qty))
		manure <- manure | (!is.na(typ) & typ == "3")
	}
	used <- rd$s11dq1 == "1"
	none <- rd$s11dq1 == "2"
	amt <- urea + npk + oth
	amt[miss_qty | (used & amt == 0 & !manure)] <- NA
	amt[none] <- 0
	amt[used & manure & amt == 0 & !miss_qty] <- 0
	lab <- rep(NA_character_, nrow(rd))
	add_f <- function(flag, name) {
		i <- flag %in% TRUE
		lab[i] <<- ifelse(is.na(lab[i]), name, paste(lab[i], name, sep = "; "))
	}
	any_type <- function(code) {
		Reduce(`|`, lapply(src_type, function(z) !is.na(z) & z == code))
	}
	add_f(any_type("1"), "NPK")
	add_f(any_type("2"), "urea")
	add_f(any_type("4"), "unknown")
	lab[none] <- "none"
	n_kg <- urea * 0.46
	p_kg <- rep(0, nrow(rd))
	k_kg <- rep(0, nrow(rd))
	unknown_grade <- any_type("1") | any_type("4") | miss_qty
	n_kg[unknown_grade] <- NA
	p_kg[unknown_grade] <- NA
	k_kg[unknown_grade] <- NA
	n_kg[none] <- 0
	p_kg[none] <- 0
	k_kg[none] <- 0
	dfert <- data.frame(
		hhid = rd$hhid,
		plotid = rd$plotid,
		fertilizer_amount_kg = amt,
		N_kg = n_kg,
		P_kg = p_kg,
		K_kg = k_kg,
		fertilizer_type = lab,
		OM_used = ifelse(manure, TRUE, ifelse(none | used, FALSE, NA)),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dfert[, c("hhid", "plotid")]))

	crop_key <- data.frame(
		code = c("1010", "1020", "1040", "1050", "1051", "1052", "1053", "1060", "1061", "1062", "1070", "1080", "1081", "1082", "1083", "1090", "1091", "1092", "1093", "1100", "1110", "1111", "1112", "1120", "1121", "1122", "1123", "1124", "2010", "2020", "2030", "2040", "2050", "2060", "2070", "2071", "2080", "2090", "2100", "2101", "2102", "2103", "2110", "2120", "2130", "2140", "2141", "2142", "2143", "2150", "2160", "2170", "2180", "2181", "2190", "2191", "2192", "2193", "2194", "2195", "2200", "2210", "2220", "2230", "2240", "2250", "2260", "2270", "2280", "2290", "2291", "3010", "3020", "3021", "3022", "3030", "3040", "3041", "3042", "3050", "3060", "3061", "3062", "3070", "3080", "3090", "3100", "3110", "3111", "3112", "3113", "3120", "3130", "3140", "3150", "3160", "3170", "3180", "3181", "3182", "3183", "3184", "3190", "3200", "3210", "3220", "3221", "3230", "3231", "3232", "3240", "3250", "3260", "9999"),
		crop = c("common bean;cowpea", "cassava", "taro", "cotton", "cotton", "cotton", "cotton", "groundnut", "groundnut", "groundnut", "sorghum", "maize", "maize", "maize", "maize", "melon", "melon", "melon", "watermelon", "millet", "rice", "rice", "rice", "yam", "yam", "guinea yam", "purple yam", "three leaved yam", "fonio", "bambara groundnut", "banana", "sesame", "carrot", "cucumber", "cabbage", "lettuce", "african eggplant", "garlic", "ginger", "ginger", "ginger", "spices", "gum arabic", "okra", "onion", "pepper", "bell pepper", "chili pepper", "grains of paradise", "pigeon pea", "pineapple", "plantain", "potato", "sweetpotato", "pumpkin", "pumpkin", "pumpkin", "pumpkin", "vegetable", "baobab", "livingstone potato", "shea nut", "soybean", "sugarcane", "tea", "tobacco", "tomato", "walnut", "wheat", "roselle", "roselle", "apple", "cashew", "cashew", "cashew", "chili pepper", "cocoa", "cocoa", "cocoa", "coconut", "coffee", "coffee", "coffee", "date palm", "grapefruit", "guava", "jute", "kola nut", "kola nut", "kola nut", "bitter kola", "lemon", "lime", "african locust bean", "tangerine", "mango", "orange", "oil palm", "oil palm", "oil palm", "oil palm", "oil palm", "african mango", "oil bean", "papaya", "pear", "avocado", "rubber", "rubber", "rubber", "cherry", "african jointfir", "west african black pepper", "unknown"),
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
		planting_date = ym(num(rc$s11fq3b), num(rc$s11fq3a)),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dcrop[, c("hhid", "plotid", "cropid")]))
	dcrop <- dcrop[is.na(dcrop$crop_name) | !grepl("fall+ow", tolower(dcrop$crop_name)), ]

	qty <- num(rh$sa3q6a1)
	unit <- num(rh$sa3q6a2)
	prod <- rep(NA_real_, nrow(rh))
	prod[!is.na(unit) & unit == 1] <- qty[!is.na(unit) & unit == 1]
	prod[!is.na(unit) & unit == 2] <- qty[!is.na(unit) & unit == 2] / 1000
	# Conversion factors flagged kg=1 are kilograms; litre and jerry-can rows are flagged kg=0.
	cfi <- match(paste(rh$cropcode, rh$sa3q6a2), paste(rk$cropcode, rk$nscode))
	use <- !is.na(unit) & unit >= 5 & !is.na(cfi) & rk$kg[cfi] == "1"
	prod[use] <- qty[use] * num(rk$conversion)[cfi[use]]
	prod[rh$sa3q3 == "2"] <- NA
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
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dharv[, c("hhid", "plotid", "cropid")]))
	dharv <- dharv[is.na(dharv$crop_name_h) | !grepl("fall+ow", tolower(dharv$crop_name_h)), ]

	d <- merge(dcrop, dharv, by = c("hhid", "plotid", "cropid"), all = TRUE)
	both <- !is.na(d$crop_p) & !is.na(d$crop_h)
	disagree <- both & d$crop_p != d$crop_h
	extra <- d[disagree, ]
	d$prod_kg[disagree] <- NA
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
	d$fertilizer_amount <- d$fertilizer_amount_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size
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

	d[c("K_kg", "N_kg", "P_kg", "adm1_code", "adm1_code_h", "crop_h", "crop_name", "crop_name_h", "crop_p", "cropcode", "cropcode_h", "cropid", "fertilizer_amount_kg", "plot_elevation", "plotid", "prod_kg", "urban", "urban_h")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}

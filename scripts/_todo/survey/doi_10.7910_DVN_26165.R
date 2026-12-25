# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# largest_parcel: TRUE if the record is for the variety on the largest rice parcel of the household; the inputs were only recorded for that parcel
# planting_week: week of the month in which the crop was planted
# harvest_week: week of the month in which the crop was harvested

## NEW VALUES
# crop: galangal
# insecticide: cartap
# fungicide: isoprothiolane, iprobenfos

carob_script <- function(path) {

"
Dissemination of Submergence-Tolerant Varieties and Associated New Production Practices to Southeast Asia

This is a household baseline survey that will measure ex-post and ex-ante economic impact of submergence to the rice farming communities in Southeast Asia. The survey has 1,173 samples that collected rice, non-rice and non-farm economic activities and production output during flood and non-flood years. Demographic characteristics, land holding, rice and non-rice production, sources of income and production practices are some of the basic variables used in the survey. In addition, mitigating measures during flood year and gender roles were also collected.
"

issues <- "
	Units of area and production are not in the variable list; they are taken as ha and kg (median rice yields of 1 to 4 t/ha).
	Indonesia has numeric codes without a code list. Season 1 (planted November to February) is taken as wet and season 2 as dry.
	The codes for land type, planting method and variety type in Indonesia, and for varieties in the Philippines, could not be decoded.
	The normal and flood years are as given by the farmers and go back to 1978. They are missing for Indonesia.
	Thailand: 'Sampanta' is taken to be in Prachin Buri and 'Sahatart' in Ubon Ratchathani, the two provinces of the project.
	Coordinates are approximate, except for Indramayu; names of provinces and districts were not checked against GADM.
"

notes <- "
	Household survey in 2008 about rice in a normal year and in a year with a flood.
	One record for each household, year, season and variety. Other crops have one record for each household, year and season.
	The files are for Cambodia (.xls), Laos (.xlsx), Central Vietnam (_1.xlsx), South Vietnam (_2.xlsx), Thailand (_1.xls or _2.xls) and Indonesia (prefix 1).
	The Philippines (Nueva Ecija and North Cotabato) have one file each, with one row for each household.
	Production in the Philippines is the number of sacks times the weight of a sack, both given by the farmer.
	flood is TRUE for the flood year. Not all fields were submerged in that year.
	The land use table repeats the rice of the variety table; it is only used for prices, other crops and rice without a variety.
	Inputs were recorded for the largest rice parcel. They are linked to the record of that household, season and variety.
	That record is for the year with the same production, or else for the normal year. Inputs without such a record are not used.
	A reported harvest of 0 has a yield of 0, as the survey is about crop loss by floods. Missing harvests are NA.
	Yield is NA for rice below 100 kg/ha (but not 0).
	Other crops without a harvest, such as young rubber trees, were removed.
	planting_date only has the year for dry season crops planted from October to December, as it is not clear in which year that was.
	Phosphate (Vietnam), NPK and other fertilizer without a formula have an unknown content, so that N, P or K is NA.
	SP36 (Indonesia, 36% P2O5) has fertilizer_type TSP, as there is no closer term.
	Active ingredients of pesticides are from general knowledge of the brand names.
	Labour is in person-days, for all activities on the largest parcel.
	NOT PROCESSED: file Tbl_Part 20C Labor_use_1.xls, where each record for Laos is repeated 20 times.
	NOT PROCESSED: inputs and labour in the Philippines, submergence by plot, income, assets, relief and food consumption.
"

	uri <- "doi:10.7910/DVN/26165"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "STRASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	## the tables of each country; the columns are the same
	files <- data.frame(
		area = c("Cambodia", "Laos", "Central Vietnam", "South Vietnam", "Thailand", "Indonesia"),
		intro = c("Tbl_Part 0 Intro.xls", "Tbl_farmercode.xlsx", "Tbl_Part 0 Intro_1.xlsx", "Tbl_Part 0 Intro_2.xlsx", "Tbl_Part 0 Intro_2.xls", "1Tbl_Part 0 Intro.xls"),
		member = c("Tbl_Part 01 HH_Info.xls", "Tbl_Part 01 HH_Info.xlsx", "Tbl_Part 01 HH_Info_1.xlsx", "Tbl_Part 01 HH_Info_2.xlsx", "Tbl_Part 01 HH_Info_2.xls", "1Tbl_Part 01 HH_Info.xls"),
		land = c("Tbl_Part 02A2B Landhold_Submerg.xls", "Tbl_Part 02A2B Landhold_Submerg.xlsx", "Tbl_Part 02A2B Landhold_Submerg_1.xlsx", "Tbl_Part 02A2B Landhold_Submerg_2.xlsx",
			"Tbl_Part 02A2B Landhold_Submerge_1.xls", "1Tbl_Part 02A2B Landhold_Submerg.xls"),
		use = c("Tbl_Part 03 Land Use.xls", "Tbl_Part 03 Land Use.xlsx", "Tbl_Part 03 Land Use_1.xlsx", "Tbl_Part 03 Land Use_2.xlsx", "Tbl_Part 03 Land Use_2.xls", "1Tbl_Part 03 Land Use.xls"),
		variety = c("Tbl_Part 04 Rice Varieties Grow.xls", "Tbl_Part 04 Rice Varieties Grow.xlsx", "Tbl_Part 04 Rice Varieties Grow_1.xlsx", "Tbl_Part 04 Rice Varieties Grow_2.xlsx",
			"Tbl_Part 04 Rice Varieties Grown_1.xls", "1Tbl_Part 04 Rice Varieties Grow.xls"),
		sales = c("Tbl_Part 05 Crop Disposal.xls", "Tbl_Part 05 Crop Disposal.xlsx", "Tbl_Part 05 Crop Disposal_1.xlsx", "Tbl_Part 05 Crop Disposal_2.xlsx",
			"Tbl_Part 05 Crop Disposal_2.xls", "1Tbl_Part 05 Crop Disposal.xls"),
		parcel = c("Tbl_Part 20 Largest_Parcel.xls", "Tbl_Part 20 Largest_Parcel.xlsx", "Tbl_Part 20 Largest_Parcel_1.xlsx", "Tbl_Part 20 Largest_Parcel_2.xlsx",
			"Tbl_Part 20 Largest_Parcel_2.xls", "1Tbl_Part 20 Largest_Parcel.xls"),
		input = c("Tbl_Part 20A Input_use.xls", "Tbl_Part 20A Input_use.xlsx", "Tbl_Part 20A Input_use_1.xlsx", "Tbl_Part 20A Input_use_2.xlsx", "Tbl_Part 20A Input_use_2.xls", "1Tbl_Part 20A Input_use.xls"),
		power = c("Tbl_Part 20B Power_use.xls", "Tbl_Part 20B Power_use.xlsx", "Tbl_Part 20B Power_use_1.xlsx", "Tbl_Part 20B Power_use_2.xlsx", "Tbl_Part 20B Power_use_2.xls", "1Tbl_Part 20B Power_use.xls"),
		labour = c("Tbl_Part 20C Labor_use.xls", "Tbl_Part 20C Labor_use.xlsx", "Tbl_Part 20C Labor_use_1.xlsx", "Tbl_Part 20C Labor_use_2.xlsx", "Tbl_Part 20C Labor_use_2.xls", "1Tbl_Part 20C Labor_use.xls")
	)

	r <- lapply(names(files)[-1], \(part) {
		x <- lapply(1:nrow(files), \(i) {
			x <- carobiner::read.excel(ff[basename(ff) == files[i, part]], col_types="text")
			names(x) <- tolower(names(x))
			x$area_name <- files$area[i]
			# farmers in Indonesia are numbered by district
			x$hhid <- paste(files$area[i], if (files$area[i] == "Indonesia") paste(substr(x$district, 1, 4), x$farmerid) else x$farmerid, sep="-")
			x
		})
		do.call(carobiner::bindr, x)
	})
	names(r) <- names(files)[-1]

	fp1 <- ff[basename(ff) == "Nueva Ecija raw data_Sub1.xls"]
	fp2 <- ff[basename(ff) == "North cotabato raw data_Sub1.xls"]
	r1 <- carobiner::read.excel(fp1, sheet="Page1", col_types="text")
	r2 <- carobiner::read.excel(fp1, sheet="Page2", col_types="text")
	r3 <- carobiner::read.excel(fp1, sheet="Page5", col_types="text")
	r4 <- carobiner::read.excel(fp2, sheet="Page1", col_types="text")
	r5 <- carobiner::read.excel(fp2, sheet="Page4", col_types="text")
	r6 <- carobiner::read.excel(fp2, sheet="Page8", col_types="text")

	## rice, by variety
	v <- r$variety
	rice <- data.frame(
		area_name = v$area_name,
		hhid = v$hhid,
		year_type = v$floodnormal,
		season_label = tolower(gsub("-", " ", v$season)),
		crop_label = "rice",
		land_type = tolower(v$landtype),
		variety = trimws(v$ricevar),
		variety_type = v$mvtv,
		method = v$cem,
		field_size = as.numeric(v$area),
		production = as.numeric(v$prod),
		plant_label = v$plmonth,
		planting_week = as.integer(substr(v$plweek, 1, 1)),
		harvest_label = v$harmonth,
		harvest_week = as.integer(substr(v$harweek, 1, 1)),
		comment = tolower(v$comments)
	)

	v <- r$use
	other <- data.frame(
		area_name = v$area_name,
		hhid = v$hhid,
		year_type = v$floodnormal,
		season_label = tolower(gsub("-", " ", v$season)),
		crop_label = tolower(v$crop),
		land_type = tolower(v$landtype),
		field_size = as.numeric(v$area),
		production = as.numeric(v$mprod),
		value = as.numeric(v$mvalue)
	)
	k <- c("hhid", "year_type", "season_label")
	price <- other[other$crop_label == "rice" & !is.na(other$value) & other$value > 0 & !is.na(other$production) & other$production > 0, ]
	price <- aggregate(price[c("value", "production")], price[k], sum)
	price$crop_price <- price$value / price$production
	rice <- merge(rice, price[c(k, "crop_price")], by=k, all.x=TRUE)

	other$crop_price <- ifelse(other$production > 0 & other$value > 0, other$value / other$production, NA)
	i <- do.call(paste, other[k]) %in% do.call(paste, rice[k])
	other <- other[!is.na(other$field_size) & !(other$crop_label == "rice" & i), ]
	other <- other[other$crop_label == "rice" | (!is.na(other$production) & other$production > 0), ]
	other$value <- NULL
	p <- unique(carobiner::bindr(rice, other))
	p$rid <- 1:nrow(p)

	seasons <- data.frame(
		season_label = c("dry season", "ds", "winter spring", "wet season", "ws", "summer autumn", "autumn winter", "1", "2", "3"),
		season = c("dry", "dry", "dry", "wet", "wet", "early wet", "late wet", "wet", "dry", NA)
	)
	p <- merge(p, seasons, by="season_label", all.x=TRUE)

	## largest rice parcel of each household
	v <- r$parcel
	big <- data.frame(
		hhid = v$hhid,
		season_label = tolower(gsub("-", " ", v$season)),
		big_variety = tolower(gsub("[ -]", "", v$variety)),
		big_area = as.numeric(v$area),
		big_production = as.numeric(v$prod),
		soil = tolower(v$soiltype),
		tenure = tolower(v$tenure),
		big_year = ifelse(grepl("flood", tolower(v$comments)), "Flood", ifelse(grepl("normal", tolower(v$comments)), "Normal", NA))
	)
	big <- merge(big, seasons, by="season_label", all.x=TRUE)
	big$season_label <- NULL
	big$big_area[big$big_area == 0] <- NA

	## material inputs
	v <- r$input
	inp <- data.frame(
		hhid = v$hhid,
		input = tolower(v$inputs),
		label = tolower(trimws(v$specify)),
		amount = ifelse(tolower(v$unit) %in% c("kg", "gio"), as.numeric(v$qty) / as.numeric(v$area), NA)
	)
	inp <- inp[!is.na(inp$input), ]
	inp$type <- "other"
	inp$type[grepl("^fert|chemical fert", inp$input)] <- "fertilizer"
	inp$type[grepl("organic", inp$input)] <- "manure"
	inp$type[grepl("^seed", inp$input)] <- "seed"
	inp$type[grepl("herbicide", inp$input)] <- "herbicide"
	inp$type[grepl("insecticide", inp$input)] <- "insecticide"
	inp$type[grepl("fungicide", inp$input)] <- "fungicide"
	inp$type[grepl("pesticide", inp$input)] <- "pesticide"
	inp$type[inp$type == "manure" & inp$label %in% "16-20-00"] <- "fertilizer"

	fert <- inp[inp$type == "fertilizer", ]
	# in Indonesia the product is in the name of the input. The numbers after SP were filled in by the spreadsheet; it is SP36
	i <- grepl("^fert ", fert$input)
	fert$label[i] <- gsub("^fert |[0-9]+$", "", fert$input[i])
	fert$label <- gsub("^kali clorua$|^kali$", "kcl", fert$label)
	fert$label[grepl("^urea", fert$label)] <- "urea"
	fert$label[fert$label %in% "16-2-0"] <- "16-20-0"
	# N, P2O5 and K2O in %
	formula <- gsub("[^0-9-]", "", fert$label)
	formula <- ifelse(grepl("^[0-9]+-[0-9]+-[0-9]+$", formula), formula, NA)
	formula[fert$label == "urea"] <- "46-0-0"
	formula[fert$label == "dap"] <- "18-46-0"
	formula[fert$label == "sp"] <- "0-36-0"
	formula[fert$label == "kcl"] <- "0-0-60"
	fert$N_fertilizer <- as.numeric(sub("-.*", "", formula)) / 100
	fert$P_fertilizer <- as.numeric(sub("^[0-9]+-([0-9]+)-.*", "\\1", formula)) * 0.4364 / 100
	fert$K_fertilizer <- as.numeric(sub(".*-", "", formula)) * 0.8301 / 100
	fert$N_fertilizer[fert$label %in% "phosphate"] <- 0
	fert$K_fertilizer[fert$label %in% "phosphate"] <- 0
	fert$N_fertilizer <- ifelse(fert$N_fertilizer %in% 0, 0, fert$N_fertilizer * fert$amount)
	fert$P_fertilizer <- ifelse(fert$P_fertilizer %in% 0, 0, fert$P_fertilizer * fert$amount)
	fert$K_fertilizer <- ifelse(fert$K_fertilizer %in% 0, 0, fert$K_fertilizer * fert$amount)
	fert$fertilizer_type <- "unknown"
	fert$fertilizer_type[formula %in% c("46-0-0", "46-00-00")] <- "urea"
	fert$fertilizer_type[formula %in% c("18-46-0", "18-46-00")] <- "DAP"
	fert$fertilizer_type[formula %in% "0-0-60"] <- "KCl"
	fert$fertilizer_type[formula %in% c("16-20-0", "16-20-00")] <- "NP"
	fert$fertilizer_type[grepl("^[1-9][0-9]*-[1-9][0-9]*-[1-9]", formula) | grepl("npk", fert$label)] <- "NPK"
	fert$fertilizer_type[fert$label %in% "sp"] <- "TSP"
	fnpk <- aggregate(fert[, c("N_fertilizer", "P_fertilizer", "K_fertilizer")], fert["hhid"], sum)
	ftype <- aggregate(fert["fertilizer_type"], fert["hhid"], \(x) paste(sort(unique(x)), collapse=";"))

	om <- inp[inp$type == "manure", ]
	om$OM_type <- "unknown"
	om$OM_type[grepl("cow|buffalo|baffalo", om$label)] <- "cattle dung"
	om$OM_type[om$label %in% c("muck", "manure")] <- "animal dung"
	om$OM_type[grepl("chicken", om$label)] <- "poultry manure"
	om$OM_type[grepl("compos", om$label)] <- "compost"
	om$OM_type[om$label %in% "rice husk"] <- "crop residue"
	omsum <- aggregate(data.frame(OM_amount=om$amount), om["hhid"], sum)
	omtype <- aggregate(om["OM_type"], om["hhid"], \(x) paste(sort(unique(x)), collapse=";"))

	seed <- inp[inp$type == "seed", ]
	seed <- aggregate(data.frame(seed_rate=seed$amount), seed["hhid"], sum)

	# active ingredients of the products
	ptab <- data.frame(
		label = c("2,4 d", "2,4-d", "clincher", "facet", "fenoxaprop", "glyphosate", "nominee", "round up", "sirius", "sofit", "whip 's",
			"abasuper", "actara", "apamectin", "aplaud", "bassa", "bassa (5 timesx 0.25kg)", "basudin", "bitox", "decis", "fastac", "furadan", "gaucho", "karate",
			"kinalux", "oshin", "padan", "padan (for 7 times)", "padan 95", "regent", "regent 2 lua do", "trebon",
			"anvil", "beam 75wp", "carbenzim", "folicur", "fuan 40 ec", "fuji-one 40 ec", "kitazin", "tilt 250nd", "tilt super", "tilt super 300 ec", "trizole 75wp", "validacine"),
		ptype = c(rep("herbicide", 11), rep("insecticide", 21), rep("fungicide", 12)),
		product = c("2,4-D", "2,4-D", "cyhalofop-butyl", "quinclorac", "fenoxaprop-p-ethyl", "glyphosate", "bispyribac-sodium", "glyphosate", "pyrazosulfuron", "pretilachlor", "fenoxaprop-p-ethyl",
			"abamectin", "thiamethoxam", "abamectin", "buprofezin", "fenobucarb", "fenobucarb", "diazinon", "dimethoate", "deltamethrin", "alpha-cypermethrin", "carbofuran", "imidacloprid", "lambda-cyhalothrin",
			"quinalphos", "dinotefuran", "cartap", "cartap", "cartap", "fipronil", "fipronil", "etofenprox",
			"hexaconazole", "tricyclazole", "carbendazim", "tebuconazole", "isoprothiolane", "isoprothiolane", "iprobenfos", "propiconazole", "difenoconazole;propiconazole", "difenoconazole;propiconazole", "tricyclazole", "validamycin")
	)
	pest <- merge(inp[inp$type %in% c("herbicide", "insecticide", "fungicide"), ], ptab, by="label", all.x=TRUE)
	pest$ptype <- ifelse(is.na(pest$ptype), pest$type, pest$ptype)
	pest$product[is.na(pest$product)] <- "unknown"
	phb <- pest[pest$ptype == "herbicide", ]
	phb <- aggregate(data.frame(herbicide_product=phb$product), phb["hhid"], \(x) paste(sort(unique(x)), collapse=";"))
	pin <- pest[pest$ptype == "insecticide", ]
	pin <- aggregate(data.frame(insecticide_product=pin$product), pin["hhid"], \(x) paste(sort(unique(x)), collapse=";"))
	pfu <- pest[pest$ptype == "fungicide", ]
	pfu <- aggregate(data.frame(fungicide_product=pfu$product), pfu["hhid"], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";"))

	pow <- data.frame(hhid = r$power$hhid, use = tolower(r$power$inputs))
	pow <- pow[grepl("tractor|animal", pow$use), ]
	pow$land_prep_traction <- ifelse(grepl("tractor", pow$use), "tractor", "animal")
	pow <- aggregate(pow["land_prep_traction"], pow["hhid"], \(x) paste(sort(unique(x)), collapse=";"))

	v <- r$labour
	lab <- data.frame(hhid = v$hhid, activity = tolower(v$inputs), labour = as.numeric(v$ctotaldays) / as.numeric(v$area))
	lab$labour[is.na(lab$labour)] <- (as.numeric(v$totaldays) / as.numeric(v$area))[is.na(lab$labour)]
	lab$weeding_labour <- ifelse(grepl("weeding", lab$activity), lab$labour, 0)
	lab <- aggregate(lab[, c("labour", "weeding_labour")], lab["hhid"], sum)

	for (x in list(fnpk, ftype, omsum, omtype, seed, phb, pin, pfu, pow, lab)) {
		big <- merge(big, x, by="hhid", all.x=TRUE)
	}
	# parcels with records of inputs, but without fertilizer, manure or pesticides
	i <- big$hhid %in% inp$hhid
	big$fertilizer_used <- ifelse(i, big$hhid %in% fert$hhid, NA)
	none <- i & !big$fertilizer_used
	big[none, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0
	big$fertilizer_type[none] <- "none"
	big$OM_used <- ifelse(i, big$hhid %in% om$hhid, NA)
	big$OM_amount[i & !big$OM_used] <- 0
	big$herbicide_used <- ifelse(i, big$hhid %in% phb$hhid, NA)
	big$insecticide_used <- ifelse(i, big$hhid %in% pin$hhid, NA)
	big$fungicide_used <- ifelse(i, big$hhid %in% pfu$hhid, NA)
	# 'pesticide' in Thailand can be any type
	j <- big$hhid %in% inp$hhid[inp$type == "pesticide"]
	big$insecticide_used[j & !big$insecticide_used] <- NA
	big$fungicide_used[j & !big$fungicide_used] <- NA

	## link the largest parcel to the record of the same household, season and variety
	m <- merge(big, p[p$crop_label == "rice", c("rid", "hhid", "season", "year_type", "variety", "field_size", "production")], by=c("hhid", "season"))
	m <- m[!is.na(m$variety) & tolower(gsub("[ -]", "", m$variety)) == m$big_variety, ]
	m <- m[is.na(m$big_year) | m$big_year == m$year_type, ]
	m$misfit <- ifelse(abs(m$field_size - m$big_area) < 0.02 & abs(m$production - m$big_production) < 2, 0, 2) + (m$year_type == "Flood")
	m <- m[order(m$hhid, m$misfit), ]
	m <- m[!duplicated(m$hhid), ]
	m <- m[, setdiff(names(m), c("hhid", "season", "big_variety", "big_area", "big_production", "big_year", "year_type", "variety", "field_size", "production", "misfit"))]
	d <- merge(p, m, by="rid", all.x=TRUE)
	d$largest_parcel <- ifelse(d$crop_label == "rice", d$rid %in% m$rid, NA)

	## Philippines, rice in the normal and in the flood year
	ne <- merge(merge(r1, r2, by="id"), r3, by="id")
	ne <- data.frame(
		area_name = "Nueva Ecija",
		hhid = paste("Nueva Ecija", ne$id, sep="-"),
		location = trimws(ne$p111_3),
		age = as.numeric(ne[["Age"]]),
		sex = tolower(ne[["Gender"]]),
		hh_size = as.numeric(ne[["Household size"]]),
		education_years = as.numeric(ne[["Years of formal education"]]),
		farming_experience = as.numeric(ne[["farming experiences"]]),
		farmland = as.numeric(ne$p155_1),
		year_type = rep(c("Normal", "Flood"), each=nrow(ne)),
		year = c(ne$norm_yr, ne$fld_yr),
		plant_label = c(ne$p28_3a, ne$p28_3b),
		harvest_label = c(ne$P515a, ne$P515b),
		method = c(ne$p28_1a, ne$p28_1b),
		field_size = as.numeric(c(ne$P514a, ne$P514b)),
		sacks = as.numeric(c(ne$p516_1a, ne$p516_1d)),
		sack_weight = as.numeric(c(ne$p516_1b, ne$p516_1e)),
		price_label = c(ne$p516_4c, ne$p516_4f)
	)
	ne$crop_price <- as.numeric(ifelse(grepl("^[0-9.]+$", ne$price_label), ne$price_label, NA))

	names(r6) <- gsub("'", "", names(r6))
	nc <- merge(merge(r4, r5, by="id"), r6, by="id")
	variety <- c(nc$p4V2_1a, nc$p4V2_1b)
	nc <- data.frame(
		area_name = "North Cotabato",
		hhid = paste("North Cotabato", nc$id, sep="-"),
		location = trimws(nc$p1I4),
		age = as.numeric(nc$p1II1),
		sex = c("male", "female")[as.integer(nc$p1II2)],
		hh_size = as.numeric(nc$p1II6_3),
		farming_experience = as.numeric(nc$p1II5),
		year_type = rep(c("Normal", "Flood"), each=nrow(nc)),
		year = c(nc$p1II10_1, nc$p1II10_2),
		plant_label = c(nc$p4V1_2a, nc$p4V1_2b),
		harvest_label = c(nc$p8IV10_2a, nc$p8IV10_2b),
		method = c(nc$p4V1a, nc$p4V1b),
		field_size = as.numeric(c(nc$p4V3a, nc$p4V3b)),
		sacks = as.numeric(c(nc$p8IV10_3b1, nc$p8IV10_3b2)),
		sack_weight = as.numeric(c(nc$p8IV10_3c1, nc$p8IV10_3c2)),
		crop_price = as.numeric(c(nc$p8IV11_21, nc$p8IV11_22))
	)
	nc$variety <- ifelse(grepl("masipag|kulapo|tulapok|california", tolower(variety)), tools::toTitleCase(tolower(variety)), NA)
	ph <- carobiner::bindr(ne, nc)
	# no weight of a sack was given if nothing was harvested
	ph$production <- ifelse(ph$sacks %in% 0, 0, ph$sacks * ph$sack_weight)
	ph <- ph[!is.na(ph$field_size) & ph$field_size > 0, ]
	ph$sex <- c(m="male", f="female", male="male", female="female")[ph$sex]
	ph$education_years[ph$education_years < 0] <- NA
	# codes 01 and 02; only farmers with code 01 answered the questions on transplanting
	ph$method <- c("01"="TPR", "02"="DSR")[ph$method]
	ph$plant_label <- month.abb[as.integer(ifelse(grepl("^[0-9]+$", ph$plant_label), ph$plant_label, NA))]
	ph$harvest_label <- month.abb[as.integer(ifelse(grepl("^[0-9]+$", ph$harvest_label), ph$harvest_label, NA))]
	ph$season <- ifelse(is.na(ph$plant_label), NA, ifelse(ph$plant_label %in% month.abb[c(11, 12, 1, 2)], "dry", "wet"))
	ph$year <- as.integer(ifelse(grepl("^(19|20)[0-9]{2}$", ph$year), ph$year, NA))
	ph$crop_label <- "rice"
	ph$sacks <- ph$sack_weight <- ph$price_label <- NULL

	## household data
	v <- r$intro
	hh <- data.frame(
		hhid = v$hhid,
		location = trimws(v$village),
		normal_year = as.integer(v$normalyear),
		flood_year = as.integer(v$floodyear),
		lat = v$geogdegree,
		lon = v$geogmins
	)
	hh <- hh[!duplicated(hh$hhid), ]

	v <- r$member
	hh <- merge(hh, aggregate(data.frame(hh_size=v$relation), v["hhid"], length), by="hhid", all.x=TRUE)
	# respondents; in Cambodia the head of the household
	i <- which(v$respondent %in% "Respondent" | (v$area_name == "Cambodia" & v$relation %in% "Head"))
	person <- data.frame(
		hhid = v$hhid[i],
		age = as.numeric(v$age[i]),
		sex = tolower(v$sex[i]),
		education_years = as.numeric(v$educyear[i])
	)
	person <- person[!duplicated(person$hhid), ]
	hh <- merge(hh, person, by="hhid", all.x=TRUE)

	v <- r$land
	v$area <- as.numeric(v$area)
	v$out <- tolower(v$tenure) %in% c("ro", "rented-out")
	farm <- aggregate(data.frame(farmland = ifelse(v$out, 0, v$area)), v["hhid"], sum)
	hh <- merge(hh, farm, by="hhid", all.x=TRUE)
	# irrigation is by plot. It is used if it is the same for all plots of the household
	water <- data.frame(
		wet_min = as.numeric(v$areaws) > 0,
		wet_max = as.numeric(v$areaws) == 0,
		dry_min = as.numeric(v$areads) > 0,
		dry_max = as.numeric(v$areads) == 0
	)
	water <- aggregate(water, v["hhid"], all)
	hh <- merge(hh, water, by="hhid", all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$year <- ifelse(d$year_type == "Flood", d$flood_year, d$normal_year)
	dry <- d$season %in% "dry"
	d$irrigated <- NA
	d$irrigated[(dry & d$dry_min %in% TRUE) | (!dry & d$wet_min %in% TRUE)] <- TRUE
	d$irrigated[(dry & d$dry_max %in% TRUE) | (!dry & d$wet_max %in% TRUE)] <- FALSE

	## share of the harvest that was sold
	v <- r$sales
	sales <- data.frame(hhid=v$hhid, year_type=v$floodnormal, crop_label=tolower(v$crop), total=as.numeric(v$totalprod), sold=as.numeric(v$qtysold))
	sales <- aggregate(cbind(total, sold) ~ hhid + year_type + crop_label, sales, sum)
	sales$percentage_sold <- ifelse(sales$total > 0 & sales$sold <= sales$total, 100 * sales$sold / sales$total, NA)
	d <- merge(d, sales[, c("hhid", "year_type", "crop_label", "percentage_sold")], by=c("hhid", "year_type", "crop_label"), all.x=TRUE)

	d <- carobiner::bindr(d, ph)

	## crops
	crops <- data.frame(
		crop_label = c("rice", "banana", "cassava", "chili", "coffee", "corn", "cucumber", "eucalyptus trees", "forage", "galingale", "green bean", "long bean", "mango",
			"melon", "onion", "rubber trees", "sugarcane", "teak", "timun", "tobacco", "vegetables", "watermelon"),
		crop = c("rice", "banana", "cassava", "chili pepper", "coffee", "maize", "cucumber", "eucalyptus", "forage crop", "galangal", "green bean", "asparagus bean", "mango",
			"melon", "onion", "rubber", "sugarcane", "teak", "cucumber", "tobacco", "vegetable", "watermelon"),
		yield_part = c("grain", "fruit", "roots", "fruit", "seed", "grain", "fruit", "wood", "aboveground biomass", "rhizome", "pod", "pod", "fruit",
			"fruit", "bulbs", "latex", "stems", "wood", "fruit", "leaves", NA, "fruit")
	)
	d <- merge(d, crops, by="crop_label", all.x=TRUE)

	d$yield <- ifelse(d$field_size > 0, d$production / d$field_size, NA)
	# a harvest of 0 is kept, as it is mostly rice that was lost to a flood
	d$yield[d$crop == "rice" & ((d$yield > 0 & d$yield < 100) | d$yield > 14000)] <- NA
	d$yield_isfresh <- TRUE
	d$seed_rate[d$seed_rate > 400] <- NA
	d$crop_price[d$crop_price <= 0] <- NA
	i <- which(d$labour > 500)
	d[i, c("labour", "weeding_labour")] <- NA
	i <- which(d$N_fertilizer > 400 | d$P_fertilizer > 150 | d$K_fertilizer > 300)
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA

	d$flood <- d$year_type == "Flood"
	d$stress <- ifelse(d$flood, "flood", NA)
	d$planting_method <- c(TPR="transplanting", DSR="direct seeding", WSR="direct seeding")[d$method]
	d$variety_type <- c(MV="improved", TV="traditional")[d$variety_type]
	d$land_type[d$area_name == "Indonesia"] <- NA

	soils <- data.frame(
		soil = c("c", "cl", "l", "s", "sc", "sl", "clay", "clay loam", "loam", "loamy sand", "loamy-sand", "sandy", "sandy clay", "sandy loam", "sandy-loam"),
		soil_texture = c("clay", "clay loam", "loam", "sand", "sandy clay", "sandy loam", "clay", "clay loam", "loam", "loamy sand", "loamy sand", "sand", "sandy clay",
			"sandy loam", "sandy loam")
	)
	d <- merge(d, soils, by="soil", all.x=TRUE)
	d$soil_type <- ifelse(is.na(d$soil_texture) & d$soil != "1", d$soil, NA)
	d$land_tenure <- c(o="owned", owned="owned", ri="rented-in", "rented-in"="rented-in", borrowed="borrowed", sharecropped="sharecropped",
		"govermment land"="government", "land of government"="government")[d$tenure]

	## dates. Only months were recorded
	pmonth <- match(d$plant_label, month.abb)
	pmonth[is.na(pmonth)] <- match(d$plant_label, c("June", "July"))[is.na(pmonth)] + 5
	hmonth <- match(d$harvest_label, month.abb)
	hmonth[is.na(hmonth)] <- match(d$harvest_label, c("June", "July"))[is.na(hmonth)] + 5
	months <- (hmonth - pmonth) %% 12
	ok <- !is.na(d$year) & !is.na(pmonth) & !(d$season %in% "dry" & pmonth > 9)
	d$planting_date <- ifelse(ok, sprintf("%d-%02d", as.integer(d$year), as.integer(pmonth)), as.character(d$year))
	ok <- ok & months %in% 2:9
	d$harvest_date <- ifelse(ok, sprintf("%d-%02d", as.integer(d$year + (hmonth < pmonth)), as.integer(hmonth)), NA)

	## location
	geo <- data.frame(
		area_name = c("Cambodia", "Cambodia", "Laos", "Laos", "Laos", "Central Vietnam", "Central Vietnam", "South Vietnam", "South Vietnam",
			"Thailand", "Thailand", "Indonesia", "Indonesia", "Nueva Ecija", "North Cotabato"),
		district = c("Stueng Sen", "Pouthisat", "Pakse", "Sanasomboun", "Sebangfai", "An Nhon", "Tuy Phuoc", "Phung Hiep", "Vinh Hung",
			"Sahatart", "Sampanta", "INDRAMAYU", "KAYU AGUNG / OKI", "San Antonio", "Pigcawayan"),
		country = c("Cambodia", "Cambodia", "Laos", "Laos", "Laos", "Vietnam", "Vietnam", "Vietnam", "Vietnam", "Thailand", "Thailand", "Indonesia", "Indonesia",
			"Philippines", "Philippines"),
		adm1 = c("Kampong Thom", "Pursat", "Champasak", "Champasak", "Khammouan", "Binh Dinh", "Binh Dinh", "Hau Giang", "Long An",
			"Ubon Ratchathani", "Prachin Buri", "Jawa Barat", "Sumatera Selatan", "Nueva Ecija", "North Cotabato"),
		adm2 = c("Stueng Saen", NA, "Pakse", "Sanasomboun", "Xebangfai", "An Nhon", "Tuy Phuoc", "Phung Hiep", "Vinh Hung",
			NA, NA, "Indramayu", "Ogan Komering Ilir", "San Antonio", "Pigcawayan"),
		longitude = c(104.89, 103.94, 105.80, 105.72, 104.95, 109.11, 109.15, 105.77, 105.78, 104.55, 101.79, NA, 104.84, 120.85, 124.42),
		latitude = c(12.71, 12.56, 15.12, 15.28, 17.08, 13.89, 13.83, 9.80, 10.88, 15.39, 14.12, NA, -3.39, 15.31, 7.28),
		geo_uncertainty = c(10000, 20000, 15000, 25000, 25000, 15000, 15000, 20000, 20000, 30000, 30000, NA, 60000, 12000, 20000)
	)
	v <- unique(r$intro[, c("hhid", "area_name", "district")])
	v <- v[!duplicated(v$hhid), ]
	v$district[v$area_name == "Cambodia" & v$district != "Stueng Sen"] <- "Pouthisat"
	v <- rbind(v, unique(data.frame(hhid=ph$hhid, area_name=ph$area_name, district=ifelse(ph$area_name == "Nueva Ecija", "San Antonio", "Pigcawayan"))))
	v <- merge(v, geo, by=c("area_name", "district"), all.x=TRUE)
	v$district <- v$area_name <- NULL
	d <- merge(d, v, by="hhid", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	# coordinates of two villages in Indonesia, in degrees and minutes (such as S=06.28.781)
	i <- which(grepl("^S=", d$lat))
	d$latitude[i] <- -(as.numeric(substr(d$lat[i], 3, 4)) + as.numeric(substr(d$lat[i], 6, 11)) / 60)
	d$longitude[i] <- as.numeric(substr(d$lon[i], 3, 5)) + as.numeric(substr(d$lon[i], 7, 12)) / 60
	d$geo_uncertainty[i] <- 2000
	d$geo_from_source[i] <- TRUE
	d$geo_source[i] <- NA

	d$currency <- c(Cambodia="KHR", Laos="LAK", Vietnam="VND", Thailand="THB", Indonesia="IDR", Philippines="PHP")[d$country]
	d$survey_year <- 2008L
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	drop <- c("rid", "area_name", "year_type", "crop_label", "season_label", "method", "production", "plant_label", "harvest_label", "comment", "soil", "tenure",
		"normal_year", "flood_year", "year", "lat", "lon", "wet_min", "wet_max", "dry_min", "dry_max")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

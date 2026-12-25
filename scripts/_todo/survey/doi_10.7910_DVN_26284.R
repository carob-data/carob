# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ethnicity: ethnic group of the household
# wealth_status: wealth of the household (well-off, average or poor)
# field_walking_time: walking time from the house to the parcel (minutes)

## NEW VALUES
# crop: paper mulberry (Broussonetia papyrifera)

carob_script <- function(path) {

"
Benchmark survey of upland rice farmers in Pak Ou district, Luang Prabang, Laos

The Integrated Upland Agriculture and Forestry Research Project (IUARP) is a multidisciplinary research project implemented by NAFRI. IUARP is designed to support the upland agricultural development strategy of the government of Laos. The major components of the strategy are to improve food security, alleviate poverty, and stabilize the environment. The project aims to collect farm-level data on household resource endowment, land use, resource allocation, and livelihood strategies for use in fine-tuning the research, delineating the target domain and establishing a benchmark for future monitoring of project impact.
"

issues <- "
	The area of crops grown with rice is the share of the parcel estimated by the farmer (often 0.5 to 2%), so that their yields and seed rates are rough.
	The harvest of chili is partly dry and partly fresh.
	Crop 'Red bean' is taken to be common bean, but it could be rice bean or cowpea.
	Coordinates are for the district, and the name of the district was not checked against GADM.
"

notes <- "
	Household survey in 2002 in eight villages in Pak Ou district; 57 households. Related surveys: doi:10.7910/DVN/26159 and 26160.
	One record for each household, parcel, plot, year and crop. Upland is for 1999 to 2002 and lowland for 2001.
	The harvest was only asked for 2001. Other years have the crop, area and seed.
	The parcel number and plot are together in the source (2.1 is plot 1 of parcel 2).
	The area of a crop in a mixture is the parcel area times the share of the crop, as computed in the source.
	Prices, sales, and the use and cost of pesticides, fertilizer and hired labour are for 2001. They are by household and crop.
	No other fertilizer was used on rice than 1 kg by one farmer (unknown type).
	Seed given as a number of plants is seed_density.
	Harvest of upland rice corrected for two farmers: 600 kg (not 60) and 2900 kg (not 1900), as in the table with the use of crops.
	The rice seed was corrected for two farmers: 30 kg (not 350) in 1999 and 90 kg (not 7) in 2001, as in the table with parcels.
	Crop code 20 is cucumber, as in the code list of doi:10.7910/DVN/26160 and in the table with the use of crops.
	Two harvests lost to wild pigs and one lost to pests have yield 0. Other harvests of 0 are NA.
	Yield set to NA: maize above 10 t/ha (2), sesame above 3 t/ha (1), cucumber above 40 t/ha (1), and chili below 50 kg/ha (1).
	seed_rate set to NA for chili of 1500 kg/ha (1) and maize of 625 kg/ha (1).
	stress is from the remarks. The remarks in Lao script are not readable.
	Fallow, and records without a crop or area, or with the unidentified crop 'large ground', were removed.
	MISSING: names of rice varieties, planting and harvest dates (only the year), land tenure and sex of the respondent.
	NOT PROCESSED: gardens, plantations, other resources, livestock, changes, food security, cost of vegetables, income and credit.
"

	uri <- "doi:10.7910/DVN/26284"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI;NAFRI",
		publication = NA,
		project = "IUARP",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Upland-1.xls"]
	r1 <- carobiner::read.excel(f, sheet="Landuse-Upland", skip=5, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Landuse-Lowland", skip=5, col_types="text")
	r3 <- carobiner::read.excel(f, sheet="Landhold-Upland", skip=6, col_types="text")
	r4 <- carobiner::read.excel(f, sheet="Landhold-Lowland", skip=6, col_types="text")
	r5 <- carobiner::read.excel(f, sheet="Demog", skip=6, col_types="text")
	r6 <- carobiner::read.excel(f, sheet="Use-Crops", skip=7, col_types="text")
	r7 <- carobiner::read.excel(f, sheet="Cost-Crops", skip=6, col_types="text")

	r1 <- r1[!is.na(r1$Areapro) & grepl("^[0-9]+$", r1$Crop), ]
	parcel <- sprintf("%.1f", as.numeric(r1$Parcel))
	d1 <- data.frame(
		land_type = "upland",
		farmer = r1$Farmer,
		planting_date = r1$Year,
		season = "wet",
		field_id = sub("\\..*", "", parcel),
		plot_id = sub(".*\\.", "", parcel),
		crop_code = as.integer(r1$Crop),
		intercropped = toupper(r1$Cropping) == "I",
		field_size = as.numeric(r1$Areapro),
		production = as.numeric(r1$Prod),
		seed = as.numeric(r1$Seed),
		seed_unit = r1$SeedUnit,
		remark = tolower(r1$Remarks)
	)
	r2 <- r2[!is.na(r2$Crop) & !is.na(r2$Areaha), ]
	d2 <- data.frame(
		land_type = "lowland",
		farmer = r2$Farmer,
		planting_date = r2$Year,
		season = c(DS="dry", WS="wet")[r2$Season],
		field_id = r2$Parcel,
		crop_code = as.integer(r2$Crop),
		intercropped = FALSE,
		field_size = as.numeric(r2$Areaha),
		production = as.numeric(r2$Prod),
		variety_type = ifelse(r2$AreaLocal == "100" & r2$Crop == "1", "traditional", NA),
		remark = tolower(r2$Remarks)
	)
	d <- carobiner::bindr(d1, d2)

	crops <- data.frame(
		crop_code = c(1:7, 9, 12, 16, 20, 21, 23, 25, 26, 28, 31, 32, 36, 39),
		crop = c("rice", "job's tears", "chili pepper", "eggplant", "sesame", "cassava", "maize", "banana", "taro", "lemon", "cucumber", "paper mulberry",
			"pumpkin", "coriander", "garlic", "common bean", "sweetpotato", "groundnut", "cotton", "pigeon pea"),
		yield_part = c("grain", "grain", "fruit", "fruit", "seed", "roots", "grain", "fruit", "tubers", "fruit", "fruit", "stems",
			"fruit", "leaves", "bulbs", "seed", "roots", "pod", "bolls", "seed")
	)
	d <- merge(d, crops, by="crop_code")

	## typing errors, see notes
	upland2001 <- d$crop == "rice" & d$land_type == "upland" & d$planting_date == "2001"
	d$production[upland2001 & d$farmer == "3"] <- 600
	d$production[upland2001 & d$farmer == "30"] <- 2900
	d$seed[d$crop == "rice" & d$farmer == "1" & d$planting_date == "1999"] <- 30
	d$seed[upland2001 & d$farmer == "44"] <- 90

	d$yield <- d$production / d$field_size
	d$yield[d$yield == 0] <- NA
	d$yield[(d$crop == "maize" & d$yield > 10000) | (d$crop == "sesame" & d$yield > 3000) | (d$crop == "cucumber" & d$yield > 40000) | (d$crop == "chili pepper" & d$yield < 50)] <- NA
	d$yield[grepl("no prod.*(wild pig|have pest)", d$remark)] <- 0

	d$seed_rate <- ifelse(d$seed_unit %in% "kg", d$seed / d$field_size, NA)
	d$seed_rate[(d$crop == "chili pepper" & d$seed_rate > 1000) | (d$crop == "maize" & d$seed_rate > 300)] <- NA
	d$seed_density <- ifelse(d$seed_unit %in% "trees", d$seed / d$field_size, NA)
	d$planting_method <- ifelse(d$crop == "rice" & d$land_type == "upland", "dibbling", NA)

	stress <- data.frame(
		pests = grepl("midge|pest|hopper", d$remark),
		birds = grepl("bird", d$remark),
		rodents = grepl("rat ", d$remark),
		wild = grepl("wild pig", d$remark),
		drought = grepl("lack of water", d$remark)
	)
	names(stress)[4] <- "wild animals"
	d$stress <- apply(stress, 1, \(i) paste(names(stress)[i], collapse=";"))
	d$stress[d$stress == ""] <- NA

	## other crops in the mixture
	k <- paste(d$farmer, d$land_type, d$planting_date, d$field_id, d$plot_id)
	mix <- split(d$crop[d$intercropped], k[d$intercropped])
	d$intercrops <- mapply(\(a, b) paste(sort(setdiff(a, b)), collapse=";"), mix[k], d$crop)
	d$intercrops[d$intercrops == ""] <- NA

	## parcels
	land <- data.frame(
		land_type = c(rep("upland", nrow(r3)), rep("lowland", nrow(r4))),
		farmer = c(r3$Farmer, r4$Farmer),
		planting_date = c(r3$Year, rep("2001", nrow(r4))),
		field_id = c(r3$Parcel, r4$Parcel),
		field_walking_time = as.numeric(c(r3$Distance, r4$Distance)),
		irrigated = c(rep(FALSE, nrow(r3)), r4$Irrig == "Irrigated")
	)
	land <- land[!is.na(land$field_id), ]
	land$irrigation_source <- ifelse(land$irrigated, "stream", "none")
	d <- merge(d, land, by=c("land_type", "farmer", "planting_date", "field_id"), all.x=TRUE)

	## sales in 2001, by household and crop
	sale <- lapply(c("Low", "Up", "Oth1", "Oth2", "Oth3", "Oth4"), \(i) {
		sold <- r6[[paste0(i, "Sale")]]
		data.frame(
			farmer = r6$Farmer,
			crop_name = if (i == "Low") "lowland" else if (i == "Up") "upland" else r6[[i]],
			crop_price = as.numeric(r6[[paste0(i, "Price")]]),
			percentage_sold = 100 * ifelse(is.na(sold), 0, as.numeric(sold)) / as.numeric(r6[[paste0(i, "Prod")]])
		)
	})
	sale <- do.call(rbind, sale)
	uses <- data.frame(
		crop_name = c("lowland", "upland", "sesame", "job'stear", "chili", "cucumber", "melon", "corn", "maize", "papermulberry", "garlic", "taro", "peanut", "eggplant", "pumpkin"),
		crop = c("rice", "rice", "sesame", "job's tears", "chili pepper", "cucumber", "cucumber", "maize", "maize", "paper mulberry", "garlic", "taro", "groundnut", "eggplant", "pumpkin"),
		rice_type = c("lowland", "upland", rep(NA, 13))
	)
	sale <- merge(sale, uses, by="crop_name")
	sale$crop_name <- NULL
	sale$planting_date <- "2001"
	d$rice_type <- ifelse(d$crop == "rice", d$land_type, NA)
	d <- merge(d, sale, by=c("farmer", "crop", "rice_type", "planting_date"), all.x=TRUE)

	## costs for rice in 2001
	ha <- as.numeric(c(r7$UpRiceArea, r7$LowRiceArea))
	pest <- as.numeric(c(r7$UpPestCost, r7$LowPestCost))
	cost <- data.frame(
		farmer = rep(r7$Farmer, 2),
		rice_type = rep(c("upland", "lowland"), each=nrow(r7)),
		planting_date = "2001",
		crop = "rice",
		pesticide_used = !is.na(pest),
		pesticide_cost = ifelse(is.na(pest), 0, pest) / ha,
		fertilizer_amount = c(ifelse(is.na(r7$UpFert), 0, as.numeric(r7$UpFert)), rep(0, nrow(r7))) / ha,
		labour_cost = as.numeric(c(r7$UpLabCost, r7$LowLabCost)) / ha
	)
	cost <- cost[!is.na(ha) & ha > 0, ]
	cost$fertilizer_used <- cost$fertilizer_amount > 0
	cost$fertilizer_type <- ifelse(cost$fertilizer_used, "unknown", "none")
	cost$N_fertilizer <- cost$P_fertilizer <- cost$K_fertilizer <- ifelse(cost$fertilizer_used, NA, 0)
	d <- merge(d, cost, by=c("farmer", "rice_type", "planting_date", "crop"), all.x=TRUE)

	## households
	hh <- data.frame(
		farmer = r5$Farmer,
		location = c("Hatzoa", "Houaylueng", "Pakcheak", "Latthahea", "Houaytham", "Houaykha", "Houaythoum", "Mokmueng")[as.integer(r5$Village)],
		hhid = paste(r5$Village, r5$Farmer, sep="-"),
		# age of the husband, or else of the wife
		age = as.numeric(ifelse(is.na(r5$AgeHusband), r5$AgeWife, r5$AgeHusband)),
		sex = ifelse(is.na(r5$AgeHusband), "female", "male"),
		hh_size = rowSums(sapply(r5[, c("Male", "Female", "Child")], as.numeric), na.rm=TRUE),
		is_head = TRUE,
		ethnicity = c("Lao Lum", "Lao Theung", "Lao Soung")[as.integer(r5$Ethnic)],
		wealth_status = c(w="well-off", a="average", p="poor")[tolower(r5$Wellbeing)]
	)
	d <- merge(d, hh, by="farmer", all.x=TRUE)

	d$country <- "Laos"
	d$adm1 <- "Louangphrabang"
	d$adm2 <- "Pak Ou"
	d$longitude <- 102.217
	d$latitude <- 20.067
	d$geo_source <- "LLM memory"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000

	d$currency <- "LAK"
	d$survey_year <- 2002L
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d <- d[, setdiff(names(d), c("farmer", "crop_code", "production", "seed", "seed_unit", "remark", "rice_type"))]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

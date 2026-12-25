# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ethnicity: ethnic group of the household

## NEW VALUES
# fertilizer_type: phosphate, potash (type known, product not known)

carob_script <- function(path) {

"
CPWF-IFAD baseline survey in Vietnam

This farm household survey is an activity under the socio-economic component of the project entitled 'Managing Rice Landscapes in Marginal Uplands for Household Food Security and Environmental Sustainability'. The objective of the project is to improve food security of farming households in the marginal highlands through more efficient production over the rice landscape. The socio-economic component focuses on analyzing how various component technologies contribute to improving farmers' livelihoods. Specific objectives are a) to describe and understand existing farm practices and livelihoods in the marginal uplands; b) to identify possible points of intervention for improving productivity and food security and initiating income growth; and c) to serve as a baseline for future impact assessment studies. Results of the survey were used in another project entitled 'Rice Landscape Management for Raising Water Productivity, Conserving Resources, and Improving Livelihoods in Upper Catchments of the Mekong and Red River Basins'.
"

issues <- "
	The areas of many small parcels in Nam Bung seem too small: yield, seed and labour per ha are much higher than on larger parcels.
	The NPK fertilizer is 3-10-5 in the code description; it could be the common 5-10-3.
	The sale price of maize (median 900 VND/kg) is far below the 2500 VND/kg in the code description.
	Crop 'Rong' is taro in the code description, but it could be edible canna (dong rieng).
	It is not stated which part of cinnamon was harvested (bark is assumed), and if tea is fresh leaves (as assumed).
	Coordinates of the villages are approximate, and the names of the districts were not checked against GADM.
"

notes <- "
	Household survey in 2006 in two villages in Van Chan district; 100 households in each village. Same questionnaire as doi:10.7910/DVN/26160 (Laos).
	One record for each household, parcel, plot, season, year and crop. Lowland is for 2005 and upland for 2001 to 2005.
	The area of crops in a mixture is the share of the plot that was estimated for the crop, so that yields are per ha of the crop.
	Inputs and labour were asked for one or more rice plots of each household, in 2005 only. They are linked by household, parcel, plot, season and variety.
	Costs of inputs of other crops, prices, sales, land tenure and irrigation are only linked to the records of 2005.
	Prices are farm gate prices by household and crop. percentage_sold is for all harvests of that crop (and type of rice) of the household.
	Labour is in person-days, for all activities. labour_cost is the cost of hired labour.
	equipment_cost is the cost of hired threshers and draught animals.
	Yield set to NA: 471 rice harvests in Nam Bung that the data owners had replaced by the average yield of the village.
	Yield set to NA: maize above 10 t/ha (50), cassava above 50 t/ha (8), taro above 40 t/ha (2) and tea below 100 kg/ha (13).
	Yield set to NA: 5 plots with several records with a different harvest for the same crop, season and year. One record was kept.
	Seed rates set to NA: rice above 300 kg/ha, maize above 60, taro above 3000 and cassava below 100 (weight of the stems).
	Fertilizer set to NA if above 1500 kg/ha of product, and labour if above 700 person-days/ha (the limit in the code description).
	Phosphorus and potassium fertilizer have an unknown product, so that P or K is NA.
	The seed rate of rice is from the table with inputs, or else from the table with land use.
	Household 99 in Suoi Giang is a copy of household 6 and was removed. One repeated record of rice inputs was not used.
	Crops other than rice without a harvest (94 records, mostly young tree crops and cassava) were removed.
	MISSING: names of pesticides, and planting and harvest dates (only the year).
	NOT PROCESSED: crops in gardens and plantations (no harvest), assets, consumption, food security, livestock and other income, credit, changes in agriculture and use of water.
"

	uri <- "doi:10.7910/DVN/26159"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "CPWF-IFAD",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "Landhold-Landuse.xls"]
	f2 <- ff[basename(ff) == "Rice inputs.xls"]
	f3 <- ff[basename(ff) == "Nonrice inputs.xls"]
	f4 <- ff[basename(ff) == "Income.xls"]
	f5 <- ff[basename(ff) == "Crop disposal.xls"]
	f6 <- ff[basename(ff) == "Family info.xls"]
	f7 <- ff[basename(ff) == "Others.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Lowland use", skip=8, col_types="text")
	r2 <- carobiner::read.excel(f1, sheet="Upland use", skip=8, col_types="text")
	r3 <- carobiner::read.excel(f1, sheet="Lowland resource", skip=6, col_types="text")
	r4 <- carobiner::read.excel(f1, sheet="Upland resource", skip=5, col_types="text")
	r5 <- carobiner::read.excel(f2, sheet="Input", skip=7, col_types="text")
	r6 <- carobiner::read.excel(f2, sheet="Labor", skip=5, col_types="text")
	r7 <- carobiner::read.excel(f3, sheet="Nonrice crop", skip=5, col_types="text")
	r8 <- carobiner::read.excel(f4, sheet="Crop sale", skip=6, col_types="text")
	r9 <- carobiner::read.excel(f5, sheet="Crop disposal", skip=5, col_types="text")
	r10 <- carobiner::read.excel(f6, sheet="Family info", skip=6, col_types="text")
	r11 <- carobiner::read.excel(f7, sheet="Agri activities", skip=7, col_types="text")

	## crops on lowland and upland parcels
	d1 <- data.frame(
		land_type = "lowland",
		hhid = paste(r1$Village, r1$Farmer, sep="-"),
		year = 2005,
		field_id = r1$Parcel,
		plot_id = r1$Plot,
		season_code = r1$Season,
		crop_code = r1$Crop,
		intercropped = r1$Cropping == "2",
		field_size = as.numeric(r1[["Area...12"]]),
		production = as.numeric(r1$Prod),
		variety_code = r1$Variety,
		mvtv = r1$MVTV,
		glutinous = r1$Glut,
		method = r1$CEMethod
	)
	d2 <- data.frame(
		land_type = "upland",
		hhid = paste(r2$Village, r2$Farmer, sep="-"),
		year = as.numeric(r2$Year),
		field_id = r2$Parcel,
		plot_id = r2$Plot,
		season_code = r2$Season,
		crop_code = r2$Crop,
		intercropped = r2$Cropping == "2",
		field_size = as.numeric(r2$Area),
		production = as.numeric(r2$Prod),
		seed = as.numeric(r2$Seed),
		variety_code = r2$Variety,
		mvtv = r2$MVTV,
		glutinous = r2$Glut,
		method = r2$CEMethod
	)
	d <- carobiner::bindr(d1, d2)
	d <- d[!is.na(d$crop_code) & (d$crop_code == "1" | !is.na(d$production)), ]

	crops <- data.frame(
		crop_code = c("1", "3", "5", "14", "15", "16", "19", "24", "25", "26", "28", "33"),
		crop = c("rice", "maize", "groundnut", "cassava", "soybean", "tea", "cinnamon", "cabbage", "pumpkin", "ginger", "longan", "taro"),
		yield_part = c("grain", "grain", "pod", "roots", "seed", "leaves", "stems", "leaves", "fruit", "rhizome", "fruit", "tubers")
	)
	d <- merge(d, crops, by="crop_code", all.x=TRUE)
	d$variety <- c("Nhi Uu 838", "Red non-glutinous", "Striped non-glutinous", "White non-glutinous", "White sticky", "Loc rice", "Local sticky", "Tien Uu 63", "Non-glutinous")[as.integer(d$variety_code)]
	d$variety_type <- c("modern", "traditional")[as.integer(d$mvtv)]
	d$variety_traits <- c("glutinous", "non-glutinous")[as.integer(d$glutinous)]
	d$season <- c("wet", "dry")[as.integer(d$season_code)]
	d$planting_date <- as.character(d$year)
	d$planting_method <- c("transplanting", "direct seeding", "direct seeding")[as.integer(d$method)]

	d$yield <- d$production / d$field_size
	# rice yields in Nam Bung that were replaced by the average of the village in that year
	imputed <- c("lowland 2005 4112", "lowland 2005 4086.3", "lowland 2005 2569",
		"upland 2001 1408.6", "upland 2001 1491.1", "upland 2002 1401.7", "upland 2002 1533.3", "upland 2003 1364.6", "upland 2003 1275",
		"upland 2004 1420.1", "upland 2004 1492.9", "upland 2005 1410.3", "upland 2005 1445.6")
	i <- grepl("^2-", d$hhid) & d$crop == "rice" & paste(d$land_type, d$year, round(d$yield, 1)) %in% imputed
	d$yield[i] <- NA
	d$yield[(d$crop == "maize" & d$yield > 10000) | (d$crop == "cassava" & d$yield > 50000) | (d$crop == "taro" & d$yield > 40000) | (d$crop == "tea" & d$yield < 100)] <- NA
	# the same crop on the same plot with different harvests
	key <- c("hhid", "land_type", "field_id", "plot_id", "season", "year", "crop", "variety")
	d$yield[duplicated(d[key]) | duplicated(d[key], fromLast=TRUE)] <- NA
	d <- d[!duplicated(d[key]), ]

	d$seed_rate <- d$seed / d$field_size
	d$seed_rate[(d$crop == "maize" & d$seed_rate > 60) | (d$crop == "taro" & d$seed_rate > 3000) | (d$crop == "cassava" & d$seed_rate < 100)] <- NA

	## other crops in the mixture
	k <- paste(d$hhid, d$land_type, d$field_id, d$year)
	mix <- split(d$crop[d$intercropped], k[d$intercropped])
	d$intercrops <- mapply(\(a, b) paste(sort(setdiff(a, b)), collapse=";"), mix[k], d$crop)
	d$intercrops[d$intercrops == ""] <- NA

	## inputs on rice
	fert <- sapply(r5[, c("FertQty1", "FertQty2", "FertQty3", "FertQty4")], \(x) ifelse(is.na(x), 0, as.numeric(x)))
	ha <- as.numeric(r5$Area)
	inp <- data.frame(
		hhid = paste(r5$Village, r5$Farmer, sep="-"),
		land_type = tolower(r5$Landtype),
		field_id = r5$Parcel,
		plot_id = r5$Plot,
		season_code = r5$Season,
		variety_code = r5[["Variety...1"]],
		year = 2005,
		crop = "rice",
		seed_input = as.numeric(r5$SeedQty) / ha,
		seed_cost = as.numeric(r5[["SeedCost...17"]]) / ha,
		fertilizer_used = rowSums(fert) > 0,
		fertilizer_amount = rowSums(fert) / ha,
		# urea is 46-0-0 and mixed fertilizer 3-10-5
		N_fertilizer = (0.46 * fert[,1] + 0.03 * fert[,3]) / ha,
		P_fertilizer = ifelse(fert[,2] > 0, NA, 0.10 * fert[,3] / 2.29 / ha),
		K_fertilizer = ifelse(fert[,4] > 0, NA, 0.05 * fert[,3] / 1.2051 / ha),
		fertilizer_type = apply(fert > 0, 1, \(i) if (any(i)) paste(c("urea", "phosphate", "NPK", "potash")[i], collapse=";") else "none"),
		fertilizer_cost = rowSums(sapply(r5[, c("FertCost1", "FertCost2", "FertCost3", "FertCost4")], as.numeric), na.rm=TRUE) / ha,
		OM_used = !is.na(r5$OrgQty),
		OM_type = ifelse(is.na(r5$OrgQty), "none", "unknown"),
		OM_amount = ifelse(is.na(r5$OrgQty), 0, as.numeric(r5$OrgQty)) / ha,
		OM_cost = as.numeric(r5$OrgCost) / ha,
		insecticide_used = !is.na(r5$Ins1Cost),
		insecticide_cost = ifelse(is.na(r5$Ins1Cost), 0, as.numeric(r5$Ins1Cost)) / ha,
		herbicide_used = !is.na(r5$Herb1Cost),
		herbicide_cost = ifelse(is.na(r5$Herb1Cost), 0, as.numeric(r5$Herb1Cost)) / ha,
		land_prep_traction = ifelse(is.na(r5$LPOwnAnimQty) & is.na(r5$LPHireAnimQty), NA, "animal"),
		equipment_cost = rowSums(sapply(r5[, c("LPHireAnimCost", "ThrHireTrCost")], as.numeric), na.rm=TRUE) / ha,
		irrigation_cost = as.numeric(r5$IrrigCost) / ha
	)
	inp <- unique(inp)
	inp[inp$fertilizer_amount > 1500, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA

	ha <- as.numeric(r6$Area)
	days <- sapply(r6[, grep("Fam$|Hire$", names(r6))], \(x) ifelse(is.na(x), 0, as.numeric(x)))
	lab <- data.frame(
		hhid = paste(r6$Village, r6$Farmer, sep="-"),
		land_type = tolower(r6$Landtype),
		field_id = r6$Parcel,
		plot_id = r6$Plot,
		season_code = r6$Season,
		labour = rowSums(days) / ha,
		weeding_labour = (days[, "HWFam"] + days[, "HWHire"]) / ha,
		labour_cost = rowSums(sapply(r6[, c("LPLCost", "CELCost", "HWLCost", "HThLCost")], as.numeric), na.rm=TRUE) / ha
	)
	lab <- unique(lab)
	lab[lab$labour > 700, c("labour", "weeding_labour")] <- NA
	inp <- merge(inp, lab, by=c("hhid", "land_type", "field_id", "plot_id", "season_code"), all.x=TRUE)

	## costs of inputs of other crops, by household
	ha <- as.numeric(r7$Area1)
	oth <- data.frame(
		hhid = paste(r7$Village, r7$Farmer, sep="-"),
		year = 2005,
		crop = c("maize", "cassava", "tea", "cinnamon", "soybean", "groundnut", "cabbage", "longan", "pumpkin", "taro")[
			match(r7$Crop, c("Maize", "Cassava", "Tea", "Cinnamon", "Soybean", "Peanut", "Cabbage", "Longan", "Pumpkin", "Rong"))],
		seed_cost = as.numeric(r7$SeedCost1) / ha,
		fertilizer_used = ifelse(is.na(r7$FertCost1), NA, TRUE),
		fertilizer_type = ifelse(is.na(r7$FertCost1), NA, "unknown"),
		fertilizer_cost = as.numeric(r7$FertCost1) / ha,
		pesticide_used = ifelse(is.na(r7$PestCost1), NA, TRUE),
		pesticide_cost = as.numeric(r7$PestCost1) / ha,
		labour_cost = as.numeric(r7$LabCost1) / ha
	)
	oth <- oth[!is.na(oth$crop), ]

	rice <- merge(d[d$crop == "rice", ], inp, by=c("hhid", "land_type", "field_id", "plot_id", "season_code", "variety_code", "year", "crop"), all.x=TRUE)
	other <- merge(d[d$crop != "rice", ], oth, by=c("hhid", "year", "crop"), all.x=TRUE)
	d <- carobiner::bindr(rice, other)
	d$seed_rate <- ifelse(is.na(d$seed_input), d$seed_rate, d$seed_input)
	d$seed_rate[d$crop == "rice" & d$seed_rate > 300] <- NA

	## prices, by household and crop
	price <- lapply(list(c("UR", "rice", "upland"), c("OR", "rice", "lowland"), c("Maize", "maize", NA), c("Cass", "cassava", NA), c("Tea", "tea", NA), c("Soy", "soybean", NA), c("Cinn", "cinnamon", NA), c("Oth1", NA, NA)), \(i) {
		x <- data.frame(
			hhid = paste(r8$Village, r8$Farmer, sep="-"),
			crop = if (i[1] == "Oth1") crops$crop[match(r8$Oth1Crop, crops$crop_code)] else i[2],
			rice_type = i[3],
			crop_price = as.numeric(r8[[paste0(i[1], "Price")]]),
			income_price = as.numeric(r8[[paste0(i[1], "Inc")]]) / as.numeric(r8[[paste0(i[1], "Qty")]])
		)
		x$crop_price <- ifelse(is.na(x$crop_price), x$income_price, x$crop_price)
		x[!is.na(x$crop_price) & !is.na(x$crop), c("hhid", "crop", "rice_type", "crop_price")]
	})
	price <- do.call(rbind, price)
	price <- price[!(price$crop == "tea" & price$crop_price < 1000), ]
	price$year <- 2005

	## share of the harvest that was sold, by household and crop
	sold <- lapply(list(c("UpTV", "rice", "upland traditional"), c("UpMV", "rice", "upland modern"), c("LowTV", "rice", "lowland traditional"), c("LowMV", "rice", "lowland modern"),
			c("Maize", "maize", NA), c("Cass", "cassava", NA), c("Tea", "tea", NA), c("Cinn", "cinnamon", NA), c("Soy", "soybean", NA)), \(i) {
		data.frame(
			hhid = paste(r9$Village, r9$Farmer, sep="-"),
			crop = i[2],
			rice_class = i[3],
			percentage_sold = 100 * as.numeric(r9[[paste0(i[1], "Sale")]]) / as.numeric(r9[[paste0(i[1], "Prod")]])
		)
	})
	sold <- do.call(rbind, sold)
	sold <- sold[which(sold$percentage_sold <= 100), ]
	sold$year <- 2005

	d$rice_type <- ifelse(d$crop == "rice", d$land_type, NA)
	d$rice_class <- ifelse(d$crop == "rice", paste(d$land_type, d$variety_type), NA)
	d <- merge(d, price, by=c("hhid", "crop", "rice_type", "year"), all.x=TRUE)
	d <- merge(d, sold, by=c("hhid", "crop", "rice_class", "year"), all.x=TRUE)

	## parcels
	land <- data.frame(
		land_type = c(rep("lowland", nrow(r3)), rep("upland", nrow(r4))),
		hhid = paste(c(r3$Village, r4$Village), c(r3$Farmer, r4$Farmer), sep="-"),
		field_id = c(r3$Parcel, r4$Parcel),
		area = as.numeric(c(r3$Area, r4$Area)),
		land_tenure = c("owned", "rented-in", "rented-out", "government")[as.integer(c(r3$Tenure, r4$Tenure))]
	)
	land <- land[!is.na(land$field_id), ]
	farm <- aggregate(data.frame(farmland = ifelse(land$land_tenure == "rented-out", 0, land$area)), land["hhid"], sum)
	land$area <- NULL
	land$year <- 2005
	d <- merge(d, land, by=c("hhid", "land_type", "field_id", "year"), all.x=TRUE)
	d <- merge(d, farm, by="hhid", all.x=TRUE)
	# all lowland parcels get water from a stream. There was no question on irrigation of the upland
	d$irrigated <- d$land_type == "lowland"
	d$irrigation_source <- ifelse(d$irrigated, "stream", "none")

	## households
	hh <- data.frame(
		hhid = paste(r10$Village, r10$Farmer, sep="-"),
		age = as.numeric(r10$HdAge),
		sex = c("male", "female")[as.integer(r10$HdGender)],
		education_years = as.numeric(r10$HdEducYrs),
		hh_size = rowSums(sapply(r10[, c("Child", "MaleTeen", "FemTeen", "MaleAd", "FemAd")], as.numeric), na.rm=TRUE),
		is_head = TRUE,
		ethnicity = c("H'Mong", "White Dao")[as.integer(r10$Ethnic)]
	)
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	fallow <- data.frame(
		hhid = paste(r11$Village, r11$Farmer, sep="-"),
		land_type = "upland",
		years_fallow = ifelse(r11$DoFallow == "0", 0, as.numeric(r11$Fallow))
	)
	d <- merge(d, fallow, by=c("hhid", "land_type"), all.x=TRUE)

	## household 1-99 is a copy of 1-6
	d <- d[d$hhid != "1-99", ]

	geo <- data.frame(
		village = c("1", "2"),
		location = c("Suoi Giang", "Nam Bung"),
		longitude = c(104.555, 104.535),
		latitude = c(21.595, 21.685),
		geo_uncertainty = c(10000, 20000)
	)
	d$village <- substr(d$hhid, 1, 1)
	d <- merge(d, geo, by="village", all.x=TRUE)
	d$country <- "Vietnam"
	d$adm1 <- "Yen Bai"
	d$adm2 <- "Van Chan"
	d$geo_source <- "LLM memory"
	d$geo_from_source <- FALSE

	d$currency <- "VND"
	d$survey_year <- 2006L
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	drop <- c("village", "crop_code", "season_code", "variety_code", "mvtv", "glutinous", "method", "year", "production", "seed", "seed_input", "rice_type", "rice_class")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

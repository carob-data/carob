# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ethnicity: ethnic group of the household
# wealth_status: wealth of the household (well-off, average or poor)

carob_script <- function(path) {

"
CPWF-IFAD Landscape Management in Laos

This farm household survey is an activity under the socio-economic component of the project entitled 'Managing Rice Landscapes in the Marginal Uplands for Household Food Security and Environmental Sustainability'. The objective of the project is to improve food security of farming households in the marginal highlands through more efficient production over the rice landscape. The socio-economic component focuses on analyzing how various component technologies contribute to improving farmers' livelihoods. Specific objectives are: a)  to describe and understand existing farm practices and livelihoods in the marginal uplands; b) to identify possible points of intervention for improving productivity and food security and initiating income growth and c) to serves as a baseline for future impact assessment.
"

issues <- "
	Tenure code 2 is 'rented-out' in the code description, but households grow crops on these parcels. land_tenure is NA for them.
	It is not stated that the rice harvest is paddy (as assumed).
	Coordinates are approximate, and the names of the districts were not checked against GADM.
"

notes <- "
	Household survey in 2006 in two villages in Luang Prabang province. Same questionnaire as doi:10.7910/DVN/26159 (Vietnam).
	One record for each household, parcel, plot, season and crop. Nearly all records are for 2005.
	Inputs and labour were asked for one or more rice plots of each household. They are linked by household, parcel, plot and season.
	Inputs for two plots or parcels together (5 cases) are used for both, per ha.
	The type of fertilizer was changed to a time by Excel: 46:00:00 is urea (46-0-0) and 16:20:00 is 16-20-0.
	Costs of inputs of other crops, prices and sales are linked by household and crop.
	Prices are farm gate prices. percentage_sold is for all harvests of that crop (and type of rice) of the household.
	Labour above 700 person-days/ha set to NA (1), as for doi:10.7910/DVN/26159.
	Labour is in person-days, for all activities. labour_cost is the cost of hired labour. Labour that is included in the hire of tractors is not known.
	equipment_cost is the cost of hired tractors and threshers.
	The lowland was transplanted (code 3 in the table with land use), and upland rice was sown in holes.
	Crop code 11 is cucumber ('not cantaloupe' in the code description).
	474 upland records for 2001 to 2004 without a harvest were removed. They only have the crop and the area.
	MISSING: names of pesticides, and planting and harvest dates (only the year).
	NOT PROCESSED: crops in gardens and plantations (no harvest), assets, consumption, food security, livestock and other income, credit, and changes and problems in agriculture.
"

	uri <- "doi:10.7910/DVN/26160"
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
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "Landhold & Landuse.xls"]
	f2 <- ff[basename(ff) == "Rice input.xls"]
	f3 <- ff[basename(ff) == "Nonrice.xls"]
	f4 <- ff[basename(ff) == "Income.xls"]
	f5 <- ff[basename(ff) == "Crop disposal.xls"]
	f6 <- ff[basename(ff) == "HHInfo.xls"]
	f7 <- ff[basename(ff) == "Farm practices.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Landuse", skip=9, col_types="text")
	r2 <- carobiner::read.excel(f1, sheet="Landhold", skip=6, col_types="text")
	r3 <- carobiner::read.excel(f2, sheet="RMatInput", skip=7, col_types="text")
	r4 <- carobiner::read.excel(f2, sheet="RLabor", skip=5, col_types="text")
	r5 <- carobiner::read.excel(f3, sheet="Nonrice", skip=4, col_types="text")
	r6 <- carobiner::read.excel(f4, sheet="Crop sale", skip=6, col_types="text")
	r7 <- carobiner::read.excel(f5, sheet="Crop disposal", skip=5, col_types="text")
	r8 <- carobiner::read.excel(f6, sheet="HHInfo", skip=6, col_types="text")
	r9 <- carobiner::read.excel(f7, sheet="Farm practices", skip=6, col_types="text")

	## crops on lowland and upland parcels
	d <- data.frame(
		land_type = tolower(r1$Environment),
		hhid = paste(r1$District, r1$Farmer, sep="-"),
		planting_date = r1$Year,
		season_code = r1$Season,
		field_id = r1$Parcel,
		plot_id = r1$Plot,
		crop_code = r1$Crop,
		intercropped = r1$Cropping == "2",
		field_size = as.numeric(r1$Area),
		yield = as.numeric(r1$Prod) / as.numeric(r1$Area),
		variety = r1$Variety,
		variety_type = c("modern", "traditional")[as.integer(r1$MVTV)],
		variety_traits = c("1"="glutinous", "2"="non-glutinous", "1,2"="glutinous;non-glutinous")[r1$Glut],
		planting_method = c("3"="transplanting", "4"="dibbling")[r1$CEMethod]
	)
	d <- d[!is.na(d$yield), ]
	d$season <- c(DS="dry", WS="wet")[d$season_code]
	varieties <- c("1"="TDK1", "2"="Khao Phekhao", "3"="Khao Chaoleuang", "4"="Khao Phedeng", "5"="Khao metgnay", "6"="Khaonone", "7"="Khao nok",
		"8"="Khao metam", "9"="Khao none noy", "10"="Khaochao Na Ngao", "2,3"="Khao Phekhao;Khao Chaoleuang", "7,3"="Khao nok;Khao Chaoleuang")
	i <- d$variety %in% names(varieties)
	d$variety[i] <- varieties[d$variety[i]]
	crops <- data.frame(
		crop_code = c("1", "2", "3", "4", "5", "7", "8", "11"),
		crop = c("rice", "maize", "job's tears", "sesame", "banana", "soybean", "groundnut", "cucumber"),
		yield_part = c("grain", "grain", "grain", "seed", "fruit", "seed", "pod", "fruit")
	)
	d <- merge(d, crops, by="crop_code", all.x=TRUE)

	## other crops in the mixture
	k <- paste(d$hhid, d$land_type, d$field_id, d$planting_date)
	mix <- split(d$crop[d$intercropped], k[d$intercropped])
	d$intercrops <- mapply(\(a, b) paste(sort(setdiff(a, b)), collapse=";"), mix[k], d$crop)
	d$intercrops[d$intercrops == ""] <- NA

	## inputs on rice
	ha <- as.numeric(r3$Area)
	amount <- ifelse(is.na(r3$FertQty1), 0, as.numeric(r3$FertQty1)) / ha
	type <- c("1.9166666666666667"="urea", "46:00:00"="urea", "16:20:00"="NP")[r3$FertType1]
	inp <- data.frame(
		hhid = paste(r3$District, r3$Farmer, sep="-"),
		land_type = c("lowland", "upland")[as.integer(r3$Landtype)],
		field_id = r3$Parcel,
		season_code = r3$Season,
		plot_id = r3$Plot,
		planting_date = "2005",
		crop = "rice",
		seed_rate = as.numeric(r3$SeedQty) / ha,
		fertilizer_used = amount > 0,
		fertilizer_type = ifelse(is.na(type), "none", type),
		fertilizer_amount = amount,
		N_fertilizer = amount * ifelse(type %in% "NP", 0.16, 0.46),
		P_fertilizer = amount * ifelse(type %in% "NP", 0.20, 0) / 2.29,
		K_fertilizer = 0,
		fertilizer_cost = ifelse(amount > 0, as.numeric(r3$FertCost1), 0) / ha,
		OM_used = FALSE,
		OM_amount = 0,
		insecticide_used = !is.na(r3$Ins1Cost),
		insecticide_cost = ifelse(is.na(r3$Ins1Cost), 0, as.numeric(r3$Ins1Cost)) / ha,
		herbicide_used = !is.na(r3$Herb1Cost),
		herbicide_cost = ifelse(is.na(r3$Herb1Cost), 0, as.numeric(r3$Herb1Cost)) / ha,
		tractor = !is.na(r3$LPOwnTrQty) | !is.na(r3$LPHireTrQty),
		animal = !is.na(r3$LPOwnAnimQty) | !is.na(r3$LPHireAnimQty),
		equipment_cost = rowSums(sapply(r3[, c("LPHireTrCost", "ThrHireTrCost")], as.numeric), na.rm=TRUE) / ha,
		irrigation_cost = as.numeric(r3$IrrigCost) / ha
	)
	inp$land_prep_traction <- ifelse(inp$tractor & inp$animal, "animal;tractor", ifelse(inp$tractor, "tractor", ifelse(inp$animal, "animal", NA)))
	inp$tractor <- inp$animal <- NULL

	ha <- as.numeric(r4$Area)
	days <- sapply(r4[, grep("Fam$|Hire$", names(r4))], \(x) ifelse(is.na(x), 0, as.numeric(x)))
	lab <- data.frame(
		hhid = paste(r4$District, r4$Farmer, sep="-"),
		land_type = c("lowland", "upland")[as.integer(r4$Landtype)],
		field_id = r4$Parcel,
		season_code = r4$Season,
		labour = rowSums(days) / ha,
		weeding_labour = (days[, "HWFam"] + days[, "HWHire"]) / ha,
		labour_cost = rowSums(sapply(r4[, c("LPLCost", "CELCost", "HWLCost", "IrrLCost", "HThLCost", "OthLCost")], as.numeric), na.rm=TRUE) / ha
	)
	lab[lab$labour > 700, c("labour", "weeding_labour")] <- NA
	# the only lowland parcel of this household is A
	lab$field_id[lab$hhid == "1-4" & lab$season_code == "DS" & lab$field_id == "D"] <- "A"
	inp <- merge(inp, lab, by=c("hhid", "land_type", "field_id", "season_code"), all.x=TRUE)

	# parcels A and B together, or plots 1 and 2 (or the parcel of farmer 1-39) together, as the sum of their areas shows
	both <- inp$field_id == "A.B" | (inp$hhid == "1-39" & inp$land_type == "upland")
	two <- inp$hhid %in% c("1-10", "1-73") & inp$land_type == "upland" & inp$field_id == "A"
	x1 <- inp[both, ]
	x1$field_id <- "A"
	x2 <- inp[both, ]
	x2$field_id <- "B"
	x3 <- inp[two, ]
	x3$plot_id <- "2"
	inp <- rbind(inp[!both, ], x1, x2, x3)

	## costs of inputs of other crops, by household
	oth <- lapply(1:5, \(i) {
		ha <- as.numeric(r5[[paste0("Area", i)]])
		data.frame(
			hhid = paste(r5$District, r5$Farmer, sep="-"),
			planting_date = "2005",
			crop_code = r5[[paste0("Crop", i)]],
			seed_cost = as.numeric(r5[[paste0("SeedCost", i)]]) / ha,
			labour_cost = as.numeric(r5[[paste0("LabCost", i)]]) / ha
		)
	})
	oth <- do.call(rbind, oth)
	oth <- oth[!is.na(oth$crop_code), ]

	rice <- merge(d[d$crop == "rice", ], inp, by=c("hhid", "land_type", "field_id", "plot_id", "season_code", "planting_date", "crop"), all.x=TRUE)
	other <- merge(d[d$crop != "rice", ], oth, by=c("hhid", "planting_date", "crop_code"), all.x=TRUE)
	d <- carobiner::bindr(rice, other)

	## prices, by household and crop
	price <- lapply(list(c("UR", "1", "upland"), c("LR", "1", "lowland"), c("Maize", "2", NA), c("Sesame", "4", NA), c("Job", "3", NA), c("Oth1", NA, NA)), \(i) {
		data.frame(
			hhid = paste(r6$District, r6$Farmer, sep="-"),
			crop_code = if (i[1] == "Oth1") r6$Oth1Crop else i[2],
			rice_type = i[3],
			crop_price = as.numeric(r6[[paste0(i[1], "Price")]])
		)
	})
	price <- do.call(rbind, price)
	price <- price[!is.na(price$crop_price), ]
	price$planting_date <- "2005"

	## share of the harvest that was sold, by household and crop
	sold <- lapply(list(c("UpTV", "1", "upland traditional"), c("LowTV", "1", "lowland traditional"), c("LowMV", "1", "lowland modern"), c("Maize", "2", NA), c("Jobs", "3", NA), c("Ses", "4", NA), c("Oth1", NA, NA)), \(i) {
		sale <- r7[[paste0(i[1], "Sale")]]
		data.frame(
			hhid = paste(r7$District, r7$Farmer, sep="-"),
			crop_code = if (i[1] == "Oth1") r7$Oth1 else i[2],
			rice_class = i[3],
			percentage_sold = 100 * ifelse(is.na(sale), 0, as.numeric(sale)) / as.numeric(r7[[paste0(i[1], "Prod")]])
		)
	})
	sold <- do.call(rbind, sold)
	sold <- sold[which(sold$percentage_sold <= 100), ]
	sold$planting_date <- "2005"

	d$rice_type <- ifelse(d$crop == "rice", d$land_type, NA)
	d$rice_class <- ifelse(d$crop == "rice", paste(d$land_type, d$variety_type), NA)
	d <- merge(d, price, by=c("hhid", "crop_code", "rice_type", "planting_date"), all.x=TRUE)
	d <- merge(d, sold, by=c("hhid", "crop_code", "rice_class", "planting_date"), all.x=TRUE)

	## parcels
	land <- data.frame(
		land_type = tolower(r2$Environment),
		hhid = paste(r2$District, r2$Farmer, sep="-"),
		planting_date = r2$Year,
		field_id = r2$Parcel,
		area = as.numeric(r2$Area),
		land_tenure = c("owned", NA, "rented-in", "government")[as.integer(r2$Tenure)],
		irrigated = tolower(r2$Environment) == "lowland",
		irrigation_source = ifelse(r2$Environment == "Upland", "none", c("none", "river;stream", "spring", "groundwater", "stream;spring")[as.integer(r2$IrrigSrc)])
	)
	land <- land[!is.na(land$field_id), ]
	now <- land[land$planting_date == "2005", ]
	farm <- aggregate(data.frame(farmland=now$area), now["hhid"], sum)
	land$area <- NULL
	d <- merge(d, land, by=c("hhid", "land_type", "field_id", "planting_date"), all.x=TRUE)
	d <- merge(d, farm, by="hhid", all.x=TRUE)

	## households
	hh <- data.frame(
		hhid = paste(r8$District, r8$Farmer, sep="-"),
		age = as.numeric(r8$HdAge),
		sex = c("male", "female")[as.integer(r8$HdGender)],
		education_years = as.numeric(r8$HdEducYrs),
		hh_size = rowSums(sapply(r8[, c("Children", "MaleAd", "FemAd")], as.numeric), na.rm=TRUE),
		is_head = TRUE,
		ethnicity = c("Lao Lum", "Lao Theung", "Lao Soung")[as.integer(r8$Ethnic)],
		wealth_status = tolower(r8$Wealth)
	)
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	fallow <- data.frame(
		hhid = paste(r9$District, r9$Farmer, sep="-"),
		land_type = "upland",
		years_fallow = as.numeric(r9$Fallow)
	)
	d <- merge(d, fallow, by=c("hhid", "land_type"), all.x=TRUE)

	geo <- data.frame(
		district = c("1", "2"),
		location = c("Silalek", "Fay"),
		adm2 = c("Xiengngeun", "Pak Ou"),
		longitude = c(102.183, 102.217),
		latitude = c(19.750, 20.067)
	)
	d$district <- substr(d$hhid, 1, 1)
	d <- merge(d, geo, by="district", all.x=TRUE)
	d$country <- "Laos"
	d$adm1 <- "Louangphrabang"
	d$geo_source <- "LLM memory"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000

	d$currency <- "LAK"
	d$survey_year <- 2006L
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d <- d[, setdiff(names(d), c("district", "crop_code", "season_code", "rice_type", "rice_class"))]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Economics of Upland Rice Production in Indonesia

The objective of the study is to review government policies on upland rice, evaluate the relationship between upland rice activities and poverty level, and identify scenarios to improve the role of upland areas in rice production in Indonesia.
"

issues <- "
	The year of planting is not in the data. The months are assumed to be for crops planted in 2001 (the survey was in 2002 and asked for last year).
	In mixed cropping the yield of each crop is for the area of the whole field, so that yields of minor crops are low.
	The nutrient contents of TSP (38%) and KCl (48%) are from the code description. These are low for these products.
	Code 2 for the source of irrigation (rain collected in ponds) is used for all upland fields in Garut and Lampung Selatan. These fields are taken as not irrigated.
	Crop 'red bean' is taken to be common bean, and 'vegetable-hiris' to be pigeon pea.
	It is not clear if the product of rice is dry, or if cassava and other crops are fresh (as assumed).
	Labour is in days as reported, with a working day of 2 to 7 hours.
"

notes <- "
	Household survey in 2002 of 220 farmers in Sukabumi, Tasikmalaya, Garut and Lampung Selatan.
	One record for each farmer, field, season and crop. Upland is for one or two fields and two seasons, and lowland (sawah) for up to four fields and three seasons.
	season is the season number in the source. Upland season 2 is mostly planted from October to January, and season 1 from June to September.
	planting_date and harvest_date are only for upland rice in the first field. Other crops and fields have no months.
	Yield is production divided by the area of the field, also for mixed crops.
	Yield set to NA if below 100 kg/ha for cereals, cassava, sweetpotato and pigeon pea, or below 50 kg/ha for chili, beans and groundnut.
	Rice seed_rate above 300 kg/ha, fertilizer above 1500 kg/ha and labour above 700 person-days/ha set to NA, as for doi:10.7910/DVN/26159.
	Upland inputs were asked for one field of each farmer, by season. They are linked by farmer, field and season. Fertilizer and pesticides are for all crops in the field.
	Lowland inputs and labour were asked for one field in the first season (labour for 112 of the 132 farmers). Some lowland fields are for several parcels together (e.g. '2,3').
	No fertilizer, manure or pesticide amount in the input tables is taken as none used.
	P and K are computed from the P2O5 and K2O contents in the code description: TSP 38%, KCl 48%, NPK 15-15-15. SP-36 has 36% P2O5.
	Seed given as sticks, trees or number of seeds is seed_density.
	pesticide_cost is for all pesticides. Some brands (Bima, Ersan, Electra, Estar, Ajinon and others) are not identified. Gandasil is a leaf fertilizer and is left out.
	A selling price of 0 is NA. percentage_sold is computed from the amount sold.
	labour_cost is for hired labour, computed from the wage, and without the cost of buffalo and tractors.
	Tenure, soil quality and irrigation are from the land table, linked by field number. Upland rice may be on a part of the field.
	Coordinates are centroids of the subdistricts. Cidaun is in Cianjur, not in Garut as in the source.
	MISSING: sex of the farmer, inputs for other fields, and labour for upland.
	NOT PROCESSED: consumption, other assets, other income, credit, reasons for choices and problems.
"

	uri <- "doi:10.7910/DVN/26193"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "Upland Rice Production.xls"]
	f2 <- ff[basename(ff) == "Wetland.xls"]
	f3 <- ff[basename(ff) == "Agric input of Upland Rice.xls"]
	f4 <- ff[basename(ff) == "Farmer Profile.xls"]
	f5 <- ff[basename(ff) == "Land ownership.xls"]
	r1 <- carobiner::read.excel(f1, sheet="Upland rice production", skip=5)
	r2 <- carobiner::read.excel(f2, sheet="Wetland", skip=9, col_types="text")
	r3 <- carobiner::read.excel(f3, sheet="Agric input of upland rice", skip=4)
	r4 <- carobiner::read.excel(f4, sheet="Farmer profile", skip=3)
	r5 <- carobiner::read.excel(f5, sheet="Land ownership", skip=4)

	seasons <- c("first", "second", "third")

	## upland production
	slots <- data.frame(
		field = c(1, 1, 2, 2),
		order = c(1, 2, 1, 2),
		parcel = c("Parcel1", "Parcel1", "Parcel 2", "Parcel 2"),
		area = c("Area...15", "Area...53", "Area2...92", "Area2...123"),
		season = c("Season1...16", "Season2...54", "Season1...93", "Season2...124")
	)
	slots <- merge(slots, data.frame(crop=1:5))
	slots <- slots[slots$field == 1 | slots$crop < 5, ]
	months <- setNames(sprintf("%02d", 1:12), month.abb)

	d1 <- lapply(1:nrow(slots), \(i) {
		s <- slots[i, ]
		p <- paste0(s$field, s$order, s$crop)
		x <- data.frame(
			land_type = "upland",
			hhid = as.character(r1$Farmer),
			field_id = as.character(r1[[s$parcel]]),
			season = seasons[r1[[s$season]]],
			field_size = r1[[s$area]] / 10000,
			crop = r1[[paste0("Crop", p)]],
			production = r1[[paste0("Prod", p)]],
			sold = as.numeric(r1[[paste0("Sold", p)]]),
			crop_price = as.numeric(r1[[paste0("Price", p)]]),
			planted = NA,
			harvested = NA
		)
		if (s$field == 1) {
			x$planted <- months[r1[[paste0("CP", s$order, "Plant")]]]
			x$harvested <- months[r1[[paste0("CP", s$order, "Harv")]]]
		}
		x[!is.na(x$crop), ]
	})
	d1 <- do.call(rbind, d1)
	d1$crop <- gsub("upland ", "", d1$crop)
	i <- d1$crop == "rice" & !is.na(d1$planted)
	d1$planting_date <- ifelse(i, paste0("2001-", d1$planted), NA)
	d1$harvest_date <- ifelse(i, paste0(ifelse(d1$harvested < d1$planted, "2002-", "2001-"), d1$harvested), NA)
	k <- paste(d1$hhid, d1$field_id, d1$season)
	d1$intercropped <- k %in% k[duplicated(k)]

	## upland inputs. The column numbers are those of the first column of each block
	zero <- \(x) ifelse(is.na(x), 0, as.numeric(x))
	seed <- list()
	inp <- list()
	for (s in 1:2) {
		first <- c(4, 61)[s]
		b <- r3[!is.na(r3[[first]]) & !is.na(r3[[first+4]]), ]
		id <- data.frame(land_type="upland", hhid=as.character(b$Farmer), field_id=sub("\\.", ",", b[[first+1]]), season=seasons[b[[first]]])
		ha <- b[[first+2]] / 10000
		for (j in 1:5) {
			# only the first crop has a column with the type of variety
			p <- first + 4 + (j-1) * 5 + (j > 1)
			seed[[length(seed)+1]] <- data.frame(id, ha,
				crop = b[[p]],
				variety = as.character(b[[p+1]]),
				variety_type = if (j == 1) c(MV="modern", TV="traditional")[b[[p+2]]] else NA,
				unit = b[[p + 2 + (j == 1)]],
				seed = as.numeric(b[[p + 3 + (j == 1)]]),
				seed_price = as.numeric(b[[p + 4 + (j == 1)]])
			)
		}
		p <- c(34, 91)[s]
		inp[[s]] <- data.frame(id, ha,
			tsp_type = b[[p+4]], npk_type = b[[p+12]],
			urea = zero(b[[p+2]]), urea_price = zero(b[[p+3]]),
			tsp = zero(b[[p+6]]), tsp_price = zero(b[[p+7]]),
			kcl = zero(b[[p+10]]), kcl_price = zero(b[[p+11]]),
			npk = zero(b[[p+14]]), npk_price = zero(b[[p+15]]),
			manure = zero(b[[p+17]]), manure_price = as.numeric(b[[p+18]]),
			pest1 = b[[p+19]], pest1_cost = zero(b[[p+21]]) * zero(b[[p+22]]),
			pest2 = b[[p+23]], pest2_cost = zero(b[[p+25]]) * zero(b[[p+26]])
		)
	}
	seed <- do.call(rbind, seed)

	## lowland production
	r2 <- r2[grepl("^[0-9]+$", r2$Farmer) & !is.na(r2$Prod11), ]
	slots <- expand.grid(field=1:4, season=1:3)
	d2 <- lapply(1:nrow(slots), \(i) {
		p <- paste0(slots$field[i], slots$season[i])
		data.frame(
			land_type = "lowland",
			hhid = r2$Farmer,
			field_id = r2[[c("Parcel 1", "Parcel 2", "Parcel3", "Parcel 4")[slots$field[i]]]],
			season = seasons[slots$season[i]],
			field_size = as.numeric(r2[[paste0("Area", slots$field[i])]]) / 10000,
			crop = "rice",
			production = as.numeric(r2[[paste0("Prod", p)]]),
			sold = as.numeric(r2[[paste0("Sold", p)]]),
			crop_price = as.numeric(r2[[paste0("Price", p)]]),
			intercropped = FALSE
		)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$production), ]

	## lowland inputs and labour
	id <- data.frame(land_type="lowland", hhid=r2$Farmer, field_id=r2$Parcel, season="first", ha=as.numeric(r2$Area) / 10000)
	seed2 <- data.frame(id,
		crop = "rice",
		variety = r2$Variety,
		variety_type = c(MV="modern", TV="traditional")[r2$MVTV],
		unit = r2$Unit,
		seed = as.numeric(r2$Qty),
		seed_price = as.numeric(r2$Price)
	)
	inp2 <- data.frame(id,
		tsp_type = r2$TSP, npk_type = r2$NPK,
		urea = zero(r2$UreaQty), urea_price = zero(r2$UreaPrice),
		tsp = zero(r2$TSPQty), tsp_price = zero(r2$TSPPrice),
		kcl = zero(r2$KClQty), kcl_price = zero(r2$KClPrice),
		npk = zero(r2$NPKQty), npk_price = zero(r2$NPKPrice),
		manure = zero(r2$ManQty), manure_price = as.numeric(r2$ManPrice),
		pest1 = r2$Pest1, pest1_cost = zero(r2$Pest1Qty) * zero(r2$Pest1Price),
		pest2 = r2$Pest2, pest2_cost = zero(r2$Pest2Qty) * zero(r2$Pest2Price)
	)
	# columns: days, hours, family (male, female), hired (male, female), wage (male, female)
	w <- sapply(r2[, 120:189], as.numeric)
	start <- c(clearing=1, land_prep=9, nursery=23, planting=31, weeding=39, fertilizing=47, spraying=55, harvest=63)
	days <- sapply(start, \(i) w[, i] * rowSums(w[, i + 2:5]))
	hired <- sapply(start, \(i) w[, i] * rowSums(w[, i + 4:5] * w[, i + 6:7]))
	inp2$labour <- rowSums(days) / inp2$ha
	inp2$weeding_labour <- days[, "weeding"] / inp2$ha
	inp2$fertilizer_labour <- days[, "fertilizing"] / inp2$ha
	inp2$labour_cost <- rowSums(hired) / inp2$ha
	inp2[which(inp2$labour > 700), c("labour", "weeding_labour", "fertilizer_labour", "labour_cost")] <- NA

	## all inputs
	inp <- carobiner::bindr(inp[[1]], inp[[2]], inp2)
	p2o5 <- ifelse(inp$tsp_type %in% c("SP-36", "SP36"), 0.36, 0.38)
	za <- inp$npk_type %in% "ZA"
	npk <- ifelse(za, 0, 0.15 * inp$npk)
	fert <- cbind(urea=inp$urea, TSP=inp$tsp, KCl=inp$kcl, NPK=ifelse(za, 0, inp$npk), DAS=ifelse(za, inp$npk, 0)) > 0
	inp$fertilizer_type <- apply(fert, 1, \(i) paste(colnames(fert)[i], collapse=";"))
	inp$fertilizer_type[inp$fertilizer_type == ""] <- "none"
	inp$fertilizer_used <- inp$fertilizer_type != "none"
	inp$fertilizer_amount <- (inp$urea + inp$tsp + inp$kcl + inp$npk) / inp$ha
	inp$N_fertilizer <- (0.46 * inp$urea + npk + 0.21 * inp$npk * za) / inp$ha
	inp$P_fertilizer <- (p2o5 * inp$tsp + npk) / 2.29 / inp$ha
	inp$K_fertilizer <- (0.48 * inp$kcl + npk) / 1.2051 / inp$ha
	too_high <- inp$fertilizer_amount > 1501
	inp[too_high, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	inp$fertilizer_cost <- (inp$urea * inp$urea_price + inp$tsp * inp$tsp_price + inp$kcl * inp$kcl_price + inp$npk * inp$npk_price) / inp$ha
	inp$OM_used <- inp$manure > 0
	inp$OM_type <- ifelse(inp$OM_used, "farmyard manure", "none")
	inp$OM_amount <- inp$manure / inp$ha
	inp$OM_cost <- ifelse(inp$OM_used, inp$OM_amount * inp$manure_price, 0)

	inp$pest1[inp$pest1 %in% "Batador"] <- "Matador"
	herbicides <- c(Roundup="glyphosate", Polaris="glyphosate")
	insecticides <- c(Furadan="carbofuran", Matador="lambda-cyhalothrin", Decis="deltamethrin", Azodrin="monocrotophos",
			Basudin="diazinon", Lentrek="chlorpyrifos", Akodan="endosulfan")
	leaf <- inp$pest2 %in% "Gandasil"
	inp$pest2[leaf] <- NA
	inp$pest2_cost[leaf] <- 0
	inp$pesticide_used <- !(is.na(inp$pest1) & is.na(inp$pest2))
	inp$pesticide_cost <- (inp$pest1_cost + inp$pest2_cost) / inp$ha
	inp$herbicide_product <- ifelse(inp$pest1 %in% names(herbicides), herbicides[inp$pest1], herbicides[inp$pest2])
	a <- insecticides[inp$pest1]
	b <- insecticides[inp$pest2]
	inp$insecticide_product <- ifelse(is.na(a), b, ifelse(is.na(b), a, paste(a, b, sep=";")))
	known <- c(NA, names(herbicides), names(insecticides))
	other <- !(inp$pest1 %in% known & inp$pest2 %in% known)
	inp$herbicide_used <- ifelse(is.na(inp$herbicide_product) & other, NA, !is.na(inp$herbicide_product))
	inp$insecticide_used <- ifelse(is.na(inp$insecticide_product) & other, NA, !is.na(inp$insecticide_product))

	inp <- inp[, c("land_type", "hhid", "field_id", "season", "fertilizer_used", "fertilizer_type", "fertilizer_amount",
		"N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost", "OM_used", "OM_type", "OM_amount", "OM_cost",
		"pesticide_used", "pesticide_cost", "herbicide_used", "herbicide_product", "insecticide_used", "insecticide_product",
		"labour", "weeding_labour", "fertilizer_labour", "labour_cost")]

	## seed
	seed <- carobiner::bindr(seed, seed2)
	seed$seed[seed$unit %in% "ons"] <- seed$seed[seed$unit %in% "ons"] / 10
	seed$unit[seed$unit %in% "ons"] <- "kg"
	seed$seed_rate <- ifelse(seed$unit == "kg", seed$seed / seed$ha, NA)
	seed$seed_density <- ifelse(seed$unit == "kg", NA, seed$seed / seed$ha)
	seed$seed_rate[seed$crop == "rice" & seed$seed_rate > 300] <- NA
	seed$seed_cost <- ifelse(seed$unit == "seeds", NA, seed$seed * seed$seed_price / seed$ha)
	seed$variety_type[seed$variety %in% c("hibrida", "pioneer")] <- "hybrid"
	seed$variety_type[seed$variety %in% c("lokal", "Lokal")] <- "traditional"
	seed$variety_type[seed$variety %in% "unggul"] <- "modern"
	seed$variety[seed$variety %in% c("hibrida", "lokal", "Lokal", "unggul", "He didn't know")] <- NA
	seed$variety <- gsub("(^|;)(\\w)", "\\1\\U\\2", gsub(", *", ";", tolower(seed$variety)), perl=TRUE)
	seed$variety <- gsub("Ir ", "IR", gsub("Randa kaya", "Randakaya", seed$variety))
	seed <- seed[!is.na(seed$crop), c("land_type", "hhid", "field_id", "season", "crop", "variety", "variety_type", "seed_rate", "seed_density", "seed_cost")]

	d <- carobiner::bindr(d1, d2)
	d <- merge(d, inp, by=c("land_type", "hhid", "field_id", "season"), all.x=TRUE)
	d$crop[d$crop == "vegetalbe-hiris"] <- "vegetable-hiris"
	d <- merge(d, seed, by=c("land_type", "hhid", "field_id", "season", "crop"), all.x=TRUE)

	crops <- data.frame(
		crop = c("rice", "maize", "cassava", "sweet potato", "radish", "peanut", "red bean", "long bean", "vegetable-hiris", "banana", "chili", "cucumber", "pumpkin", "watermelon", "tea", "leaf for silkworm"),
		name = c("rice", "maize", "cassava", "sweetpotato", "radish", "groundnut", "common bean", "asparagus bean", "pigeon pea", "banana", "chili pepper", "cucumber", "pumpkin", "watermelon", "tea", "mulberry"),
		yield_part = c("grain", "grain", "roots", "roots", "roots", "pod", "seed", "pod", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "leaves", "leaves"),
		min_yield = c(100, 100, 100, 100, 0, 50, 50, 50, 100, 0, 50, 0, 0, 0, 0, 0)
	)
	d <- merge(d, crops, by="crop")
	d$crop <- d$name

	k <- paste(d$land_type, d$hhid, d$field_id, d$season)
	mix <- split(d$crop, k)
	d$intercrops <- mapply(\(a, b) paste(sort(setdiff(a, b)), collapse=";"), mix[k], d$crop)
	d$intercrops[d$intercrops == ""] <- NA

	d$yield <- d$production / d$field_size
	d$yield[d$yield < d$min_yield] <- NA
	d$percentage_sold <- 100 * d$sold / d$production
	d$crop_price[d$crop_price == 0] <- NA

	## fields
	land <- lapply(0:7, \(i) {
		x <- r5[, 5:9 + 7 * i]
		names(x) <- c("area", "topography", "quality", "irrigation", "tenure")
		data.frame(hhid=as.character(r5$Farmer), field_id=as.character(i + 1), x)
	})
	land <- do.call(rbind, land)
	land <- land[!is.na(land$area), ]
	farm <- aggregate(data.frame(farmland=land$area / 10000), land["hhid"], sum)
	land <- data.frame(land[, c("hhid", "field_id")],
		land_tenure = c("owned", "sharecropped or rented-in", "government", NA, "village", NA, "parents")[land$tenure],
		soil_quality = c("very fertile", "fertile", "average", "less fertile")[land$quality],
		irrigated = land$irrigation == 1
	)
	land$irrigation_source <- ifelse(land$irrigated, "canal", "none")
	d <- merge(d, land, by=c("hhid", "field_id"), all.x=TRUE)

	## farmers
	villages <- c("1"="Jampangtengah", "2"="Sukasirna", "3"="Warnajati", "4"="Dirgahayu", "5"="Tenjowaringin")
	hh <- data.frame(
		hhid = as.character(r4$Farmer),
		subdistrict = r4$Subdistrict,
		location = ifelse(r4$Village %in% names(villages), villages[r4$Village], r4$Village),
		age = r4$Age,
		hh_size = r4$Hhsize,
		education = c("none", "primary (incomplete)", "primary", "lower secondary", "upper secondary")[r4$Educ],
		farming_experience = r4$Experience
	)
	hh <- merge(hh, farm, by="hhid", all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	geo <- data.frame(
		subdistrict = c(1:6, 9),
		adm1 = c(rep("Jawa Barat", 6), "Lampung"),
		adm2 = c("Sukabumi", "Sukabumi", "Tasikmalaya", "Tasikmalaya", "Garut", "Cianjur", "Lampung Selatan"),
		adm3 = c("Jampang Tengah", "Cibadak", "Kadipaten", "Salawu", "Malangbong", "Cidaun", "Penengahan"),
		longitude = c(106.7904, 106.7629, 108.1161, 107.9842, 108.082, 107.350, 105.6878),
		latitude = c(-7.0681, -6.8947, -7.1191, -7.3728, -7.0572, -7.450, -5.7498),
		geo_uncertainty = c(12597, 8590, 5603, 9387, 8503, 15000, 8996)
	)
	d <- merge(d, geo, by="subdistrict", all.x=TRUE)
	d$geo_source <- "GADM 4.1, adm3"
	d$geo_from_source <- FALSE

	d$country <- "Indonesia"
	d$currency <- "IDR"
	d$survey_year <- 2002L
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d <- d[, setdiff(names(d), c("subdistrict", "name", "min_yield", "production", "sold", "planted", "harvested"))]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

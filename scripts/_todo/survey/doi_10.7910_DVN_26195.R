# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# village_stress: stress that the village is prone to, as recorded in the survey (submergence, drought, salinity)
# largest_parcel: is this the largest rice parcel of the household in that season? Inputs, labour and dates were only asked for that parcel
# planting_week, harvest_week: week of the month (1 to 4) of planting and harvest

## NEW VALUES
# insecticide_product: beta-cypermethrin, cartap

carob_script <- function(path) {

"
Green Super Rice for the Resource Poor of Asia and Africa (GSR) - Phase 2

1. Assessing the performance of GSR varieties;   2. Initial tracking of seed distribution among farmers of their first harvest;   3. Identify farmers' response and reaction to the performance of GSR varieties;   4. Similar approach will be implemented in Bangladesh as soon as the seeds are available and  5. Monitoring of GSR varieties performance across seasons.
"

issues <- "
	The crop year is not given. It is taken as 2012 for both seasons (interviews in January to March 2013).
	The brands of many pesticides were not identified and are 'unknown' (e.g. Rogue, the main herbicide).
	The Green Super Rice lines are only known by their short names (e.g. 112A, 122A, 105, FFZ).
	Many farmers had no harvest in the wet season, mostly without a reason; their yield is NA.
"

notes <- "
	Survey of 185 rice farmers in five municipalities of Laguna, after they received seed of Green Super Rice (GSR) lines.
	The same households are in doi:10.7910/DVN/26194 (Philippines), one year earlier, with the same hhid. The records are not the same.
	One record for each plot, season and crop, and for each variety of rice (tables 03 and 04a).
	Dates, inputs, machines and labour were asked for the largest rice parcel in each season, and are linked to that rice plot (largest_parcel).
	The largest parcel is the plot with planting and harvest months. Inputs were linked by household, season and variety.
	Yields were reported by farmers (production / area). Production is in cavans, with the kg per cavan of each farmer.
	Four records with unit 'kg' are also in cavans.
	A harvest of 0 has yield 0 if a flood was recorded. Other harvests of 0 are NA.
	planting_date is only the year where the month was not asked or impossible for the harvest month.
	Labour is in person-days (persons x days x hours / 8). It is NA if part of the work was paid by contract.
	plot_labour_hh and plot_labour_hired are for the whole parcel.
	equipment_cost is for hired machines and animals. It is NA if the cost was not given (often a share of the harvest).
	Animals are assumed to be used for land preparation. Bags of fertilizer are 50 kg.
	Active ingredients of pesticides were derived from the brand names.
	Inputs per ha of plots below 0.1 ha, and fertilizer above 300 kg N/ha or 100 kg P/ha, are NA.
	Yields below 100 or above 14000 kg/ha are NA.
	Variety names are standardized ('222' and 'rc-222' are Rc222).
	The tables are also in 'GSR_Phase2_Phils data sets_Orlee Velarde.xlsx', which is not used.
	NOT PROCESSED: rodenticides, land rent, depth and duration of floods (02).
	NOT PROCESSED: desired traits and reasons for growing a variety (04b), seed given to other farmers (07), non-farm labour and other income (08), credit (09), training (10).
"

	uri <- "doi:10.7910/DVN/26195"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "Green Super Rice (GSR)",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "survey:doi_10.7910_DVN_26194",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 75
	)

	f0 <- ff[basename(ff) == "tbl00surveyinfo.xlsx"]
	f1 <- ff[basename(ff) == "tbl01hhinfo_x.xlsx"]
	f2 <- ff[basename(ff) == "tbl02landholding_x.xlsx"]
	f3 <- ff[basename(ff) == "tbl03landuse_x.xlsx"]
	f4 <- ff[basename(ff) == "tbl04aricevariety_x.xlsx"]
	f5 <- ff[basename(ff) == "tbl05cropdisposal_x.xlsx"]
	f6 <- ff[basename(ff) == "tbl06matinputs_x.xlsx"]
	f7 <- ff[basename(ff) == "tbl06poweruse_x.xlsx"]
	f8 <- ff[basename(ff) == "tbl06laborinput_x.xlsx"]
	f9 <- ff[basename(ff) == "tbl08seedsource_x.xlsx"]

	r0 <- carobiner::read.excel(f0, col_types="text")
	r1 <- carobiner::read.excel(f1, col_types="text")
	r2 <- carobiner::read.excel(f2, col_types="text")
	r3 <- carobiner::read.excel(f3, col_types="text")
	r4 <- carobiner::read.excel(f4, col_types="text")
	r5 <- carobiner::read.excel(f5, col_types="text")
	r6 <- carobiner::read.excel(f6, col_types="text")
	r7 <- carobiner::read.excel(f7, col_types="text")
	r8 <- carobiner::read.excel(f8, col_types="text")
	r9 <- carobiner::read.excel(f9, col_types="text")

	## all plots, seasons and crops. Rice has one record for each variety
	rice <- data.frame(
		hhid = paste0("PHL-", r4$farmerid),
		parcel = r4$parcel,
		plot = r4$plot,
		subplot = r4$subplot,
		season_label = tolower(r4$season),
		crop_label = "rice",
		variety = trimws(r4$ricevar),
		variety_type = r4$mvtv,
		planting_method = tolower(r4$cem),
		land_type = tolower(r4$landtype),
		field_size = as.numeric(r4$area),
		# production is in cavans
		production = as.numeric(r4$prodloc) * as.numeric(r4$kgperunit),
		big_price = as.numeric(r4$prodprice),
		plantmonth = match(r4$plantmonth, month.abb),
		planting_week = as.integer(substr(r4$plantweek, 1, 1)),
		harvestmonth = match(r4$harvestmonth, month.abb),
		harvest_week = as.integer(substr(r4$harvestweek, 1, 1)),
		maturity_days = as.numeric(r4$maturity),
		comment = tolower(r4$comments)
	)
	# one record is repeated
	rice <- unique(rice)

	other <- data.frame(
		hhid = paste0("PHL-", r3$farmerid),
		parcel = r3$parcel,
		plot = r3$plot,
		season_label = tolower(r3$season),
		crop_label = tolower(trimws(r3$crop)),
		land_type = tolower(r3$landtype),
		field_size = as.numeric(r3$area),
		production = as.numeric(r3$prodloc) * as.numeric(r3$kgperunit),
		crop_price = as.numeric(r3$price),
		comment = tolower(r3$comments)
	)

	# rice is in both tables: use the variety table, and only take the price and comments from the land use table
	k <- c("hhid", "parcel", "plot", "season_label")
	price <- other[other$crop_label == "rice", ]
	price$crop_price[price$crop_price == 0] <- NA
	price$use_comment <- ifelse(is.na(price$comment), "", price$comment)
	price <- merge(aggregate(price["crop_price"], price[k], mean, na.rm=TRUE), aggregate(price["use_comment"], price[k], \(x) paste(unique(x), collapse=" ")), by=k)
	rice <- merge(rice, price, by=k, all.x=TRUE)
	p <- carobiner::bindr(rice, other[other$crop_label != "rice", ])
	p$rid <- 1:nrow(p)
	p$yield <- p$production / p$field_size

	land <- data.frame(
		hhid = paste0("PHL-", r2$farmerid),
		parcel = r2$parcel,
		plot = r2$plot,
		land_tenure = tolower(r2$tenure),
		soil = tolower(trimws(r2$soiltype)),
		source = tolower(trimws(r2$irrigsource)),
		wet_irrigated = as.numeric(r2$areaws) > 0,
		dry_irrigated = as.numeric(r2$areads) > 0
	)
	land <- land[!duplicated(land[, c("hhid", "parcel", "plot")]), ]
	p <- merge(p, land, by=c("hhid", "parcel", "plot"), all.x=TRUE)

	## largest rice parcel of the household in each season: the plots with dates. Some households have two, with different varieties
	p$pid <- tolower(paste(p$hhid, p$season_label, p$variety))
	big <- p[!is.na(p$plantmonth) | !is.na(p$harvestmonth), c("rid", "pid", "field_size", "plantmonth", "planting_week", "harvestmonth", "harvest_week", "big_price")]
	names(big)[names(big) == "field_size"] <- "big_area"
	big <- big[order(-big$big_area), ]
	big <- big[!duplicated(big$pid), ]
	# inputs of five very small plots (GSR lines) are much too high per ha. They were probably for a larger area
	big$big_area[big$big_area < 0.1] <- NA
	p <- p[, setdiff(names(p), c("pid", "plantmonth", "planting_week", "harvestmonth", "harvest_week", "big_price"))]

	## material inputs of the largest parcel
	inp <- data.frame(
		pid = tolower(paste0("PHL-", r6$farmerid, " ", r6$season, " ", trimws(r6$ricevar))),
		input = tolower(r6$matinputs),
		label = tolower(trimws(r6$specify)),
		unit = tolower(trimws(r6$unit)),
		quantity = as.numeric(r6$quantity),
		cost = as.numeric(r6$cost)
	)
	inp <- merge(inp, big[, c("pid", "big_area")], by="pid")
	# bags of fertilizer are 50 kg. One quantity of 150 'bags' is in kg, as the price shows
	inp$quantity <- ifelse(inp$unit == "kg" | inp$quantity > 100, inp$quantity, ifelse(inp$unit == "bag" & inp$input == "fertilizer", inp$quantity * 50, NA))
	inp$amount <- inp$quantity / inp$big_area
	inp$cost <- inp$cost / inp$big_area

	# nutrient content in %, elements. Grades are N-P2O5-K2O
	ftab <- data.frame(
		label = c("urea", "46-0-0", "ammonium sulfate", "21-0-0", "16-20-0", "14-14-14", "foliar"),
		fertilizer_type = c("urea", "urea", "DAS", "DAS", "NP", "NPK", "foliar"),
		N = c(46, 46, 21, 21, 16, 14, NA),
		P = c(0, 0, 0, 0, 20, 14, NA) * 0.4364,
		K = c(0, 0, 0, 0, 0, 14, NA) * 0.8301
	)
	fert <- merge(inp[inp$input == "fertilizer", ], ftab, by="label", all.x=TRUE)
	fert$fertilizer_type[is.na(fert$fertilizer_type)] <- "unknown"
	fert$N_fertilizer <- ifelse(fert$N == 0, 0, fert$amount * fert$N / 100)
	fert$P_fertilizer <- ifelse(fert$P == 0, 0, fert$amount * fert$P / 100)
	fert$K_fertilizer <- ifelse(fert$K == 0, 0, fert$amount * fert$K / 100)
	fert$fertilizer_cost <- fert$cost
	fnpk <- aggregate(fert[, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")], fert["pid"], sum)
	# rates that cannot be right
	i <- which(fnpk$N_fertilizer > 300 | fnpk$P_fertilizer > 100)
	fnpk[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	ftype <- aggregate(fert["fertilizer_type"], fert["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	om <- inp[inp$input == "organic fertilizer", ]
	om$OM_type <- "unknown"
	om$OM_type[grepl("^chi", om$label)] <- "poultry manure"
	om$OM_type[grepl("animal manure", om$label)] <- "animal dung"
	om$OM_type[grepl("rice sukot", om$label)] <- "straw"
	names(om)[names(om) == "amount"] <- "OM_amount"
	names(om)[names(om) == "cost"] <- "OM_cost"
	omsum <- aggregate(om[, c("OM_amount", "OM_cost")], om["pid"], sum)
	omtype <- aggregate(om["OM_type"], om["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	seed <- inp[inp$input == "seeds", ]
	seed <- aggregate(data.frame(seed_rate=seed$amount, seed_cost=seed$cost), seed["pid"], sum)
	# some records are for land preparation or crop share
	irr <- inp[grepl("^irrigati", inp$input) & !grepl("^land|share", inp$label), ]
	irr <- aggregate(data.frame(irrigation_cost=irr$cost), irr["pid"], sum)

	# active ingredients of the products
	ptab <- data.frame(
		pattern = c("padan|cartap", "brodan|broadan|^rodan", "karate", "decis", "magnum|magnun|bushwa|buswak|boswak|cymbus|cyperm|superm", "chix", "furadan", "lannate", "malath?ion", "prevathon", "hytox",
			"lu[sd]c[iu]|lsuci|luscd", "nomi", "machete", "alm[ei]x", "gramo[xz]one", "2-4-?d|^24-d", "londax", "topshot", "rogue|rouge|roguw"),
		type = c(rep("insecticide", 11), "molluscicide", rep("herbicide", 8)),
		product = c("cartap", "chlorpyrifos;fenobucarb", "lambda-cyhalothrin", "deltamethrin", "cypermethrin", "beta-cypermethrin", "carbofuran", "methomyl", "malathion", "chlorantraniliprole", "isoprocarb",
			"niclosamide", "bispyribac-sodium", "butachlor", "chlorimuron-ethyl;metsulfuron", "paraquat dichloride", "2,4-D", "bensulfuron methyl", "cyhalofop-butyl;penoxsulam", "unknown")
	)
	pest <- inp[inp$input %in% c("insecticide", "herbicide", "pesticide", "molloscide application"), ]
	pest$product <- "unknown"
	# most of the products recorded as 'pesticide' are insecticides
	pest$type <- c(insecticide="insecticide", pesticide="insecticide", herbicide="herbicide", "molloscide application"="molluscicide")[pest$input]
	pest$type[grepl("snail|kuhol|pellet|bayonet|surekill|mollosc", pest$label)] <- "molluscicide"
	for (i in 1:nrow(ptab)) {
		j <- grepl(ptab$pattern[i], pest$label)
		pest$product[j] <- ptab$product[i]
		pest$type[j] <- ptab$type[i]
	}
	products <- aggregate(pest["product"], pest[c("pid", "type")], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";"))
	pcost <- aggregate(pest["cost"], pest[c("pid", "type")], sum)
	phb <- merge(products[products$type == "herbicide", c("pid", "product")], pcost[pcost$type == "herbicide", c("pid", "cost")], by="pid")
	names(phb) <- c("pid", "herbicide_product", "herbicide_cost")
	pin <- merge(products[products$type == "insecticide", c("pid", "product")], pcost[pcost$type == "insecticide", c("pid", "cost")], by="pid")
	names(pin) <- c("pid", "insecticide_product", "insecticide_cost")
	pmo <- merge(products[products$type == "molluscicide", c("pid", "product")], pcost[pcost$type == "molluscicide", c("pid", "cost")], by="pid")
	names(pmo) <- c("pid", "molluscicide_product", "molluscicide_cost")

	## animal and machine power
	pow <- data.frame(
		pid = tolower(paste0("PHL-", r7$farmerid, " ", r7$season, " ", trimws(r7$ricevar))),
		use = tolower(r7$poweruse),
		cost = ifelse(tolower(r7$hireowned) == "hired", as.numeric(r7$cost), 0)
	)
	pow <- merge(pow, big[, c("pid", "big_area")], by="pid")
	pow$equipment_cost <- pow$cost / pow$big_area
	ecost <- aggregate(pow["equipment_cost"], pow["pid"], sum)
	pow$land_prep_traction <- c("animal"="animal", "hand tractor"="2 wheel tractor", "power tiller"="power tiller")[pow$use]
	pow <- pow[!is.na(pow$land_prep_traction), ]
	pow <- aggregate(pow["land_prep_traction"], pow["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	## labour in person-days of 8 hours
	lab <- data.frame(
		pid = tolower(paste0("PHL-", r8$farmerid, " ", r8$season, " ", trimws(r8$ricevar))),
		activity = tolower(paste(r8$laborinput, r8$specify)),
		plot_labour_hh = as.numeric(r8$famlyno) * as.numeric(r8$famlyday) * as.numeric(r8$famlyhr) / 8,
		plot_labour_hired = as.numeric(r8$hiredno) * as.numeric(r8$hiredday) * as.numeric(r8$hiredhr) / 8,
		contract = as.numeric(r8$contractcost)
	)
	lab$plot_labour_hired[lab$contract > 0 & lab$plot_labour_hired == 0] <- NA
	lab <- merge(lab, big[, c("pid", "big_area")], by="pid")
	lab$labour <- (lab$plot_labour_hh + lab$plot_labour_hired) / lab$big_area
	lab$weeding_labour <- ifelse(grepl("weed", lab$activity), lab$labour, 0)
	lab <- aggregate(cbind(plot_labour_hh, plot_labour_hired, labour, weeding_labour) ~ pid, lab, sum, na.action=na.pass)

	for (x in list(fnpk, ftype, omsum, omtype, seed, irr, phb, pin, pmo, ecost, pow, lab)) {
		big <- merge(big, x, by="pid", all.x=TRUE)
	}
	# parcels with records of inputs, but without fertilizer, manure or pesticides
	i <- big$pid %in% inp$pid
	big$fertilizer_used <- ifelse(i, big$pid %in% fert$pid, NA)
	none <- i & !big$fertilizer_used
	big[none, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0
	big$fertilizer_type[none] <- "none"
	big$OM_used <- ifelse(i, big$pid %in% om$pid, NA)
	big$OM_amount[i & !big$OM_used] <- 0
	big$herbicide_used <- ifelse(i, big$pid %in% phb$pid, NA)
	big$insecticide_used <- ifelse(i, big$pid %in% pin$pid, NA)
	big$molluscicide_used <- ifelse(i, big$pid %in% pmo$pid, NA)
	big$pid <- big$big_area <- NULL

	d <- merge(p, big, by="rid", all.x=TRUE)
	d$largest_parcel <- ifelse(d$crop_label == "rice", d$rid %in% big$rid, NA)
	# not known for some households
	d$largest_parcel[!(paste(d$hhid, d$season_label) %in% paste(d$hhid, d$season_label)[d$largest_parcel %in% TRUE])] <- NA

	## crops. Fallow plots, and rice without a variety (not planted), are removed
	crops <- data.frame(
		crop_label = c("rice", "corn", "veg"),
		crop = c("rice", "maize", "vegetable"),
		yield_part = c("grain", "grain", NA)
	)
	d <- merge(d, crops, by="crop_label", all.x=TRUE)
	d <- d[!is.na(d$crop) & !(tolower(d$variety) %in% "fallow"), ]
	d <- d[!is.na(d$variety) | d$crop != "rice", ]

	## seasons, with the year and first month of planting
	seasons <- data.frame(
		season_label = c("ws", "ds", "all year"),
		season = c("wet", "dry", NA),
		year = c(2012, 2011, 2012),
		first = c(3, 8, 1)
	)
	d <- merge(d, seasons, by="season_label", all.x=TRUE)

	d$irrigated <- ifelse(d$season == "dry", d$dry_irrigated, d$wet_irrigated)
	sources <- data.frame(
		source = c("bukal", "canal", "dam", "lake", "nia", "nia+pump", "pond", "private", "pump", "rainfed", "river", "sapa", "spring", "stream", "water pump", "waterpump", "well"),
		irrigation_source = c("spring", "canal", "dam", "lake", "canal", "canal;unknown", "pond", "unknown", "unknown", "none", "river", "stream", "spring", "stream", "unknown", "unknown", "groundwater")
	)
	d <- merge(d, sources, by="source", all.x=TRUE)
	d$irrigated[d$source %in% "rainfed"] <- FALSE
	d$irrigation_source[d$irrigated %in% FALSE] <- "none"

	d$soil_texture <- ifelse(d$soil %in% c("clay", "loam", "sandy loam"), d$soil, NA)
	d$soil_type <- ifelse(d$soil %in% "sandy", "sandy", NA)
	d$variety_type <- c(MV="improved", TV="traditional")[d$variety_type]
	d$planting_method <- c(dsr="direct seeding", tpr="transplanting")[d$planting_method]

	## varieties
	d$vid <- tolower(paste(d$hhid, d$season_label, gsub("[ -]", "", d$variety)))
	v <- tolower(d$variety)
	v <- gsub("^rc?[ -]*([0-9][0-9])", "rc\\1", v)
	i <- grepl("^[12][0-9][0-9]$", v) & !(v %in% c("105", "108", "112", "122"))
	v[i] <- paste0("rc", v[i])
	v <- gsub("^gsr ?", "", v)
	v <- gsub("^sl[ -]*", "sl", v)
	v <- gsub("^ir[ -]*", "ir", v)
	v <- gsub("^th[ -]*", "th", v)
	v <- gsub("hyrid", "hybrid", v)
	# lines of Green Super Rice
	v <- ifelse(grepl("^(sl|ir|th)[0-9]|^1[0-9][0-9][as]$|^ffz$", v), toupper(v), gsub("^rc", "Rc", v))
	d$variety <- v

	## stresses mentioned in the comments
	d$comment <- paste(d$comment, d$use_comment)
	d$stress <- NA
	d$stress[grepl("flood|under water", d$comment)] <- "flood"
	d$stress[grepl("tungro", d$comment)] <- "disease"

	## household and location
	hh <- data.frame(
		hhid = paste0("PHL-", r0$farmerid),
		interview_date = as.character(as.Date(as.numeric(r0$interviewdate), origin="1899-12-30")),
		district = trimws(r0$district),
		location = trimws(r0$village),
		market_distance = as.numeric(r0$distance)
	)
	prone <- cbind(
		ifelse(r0$submergence %in% "-1", "submergence", NA),
		ifelse(r0$drought %in% "-1", "drought", NA),
		ifelse(r0$salinity %in% "-1", "salinity", NA)
	)
	hh$village_stress <- apply(prone, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	hh$village_stress[hh$village_stress == ""] <- NA

	hh <- merge(hh, aggregate(data.frame(hh_size=r1$relation), data.frame(hhid=paste0("PHL-", r1$farmerid)), length), by="hhid", all.x=TRUE)
	respondent <- r1[tolower(r1$relation) %in% "respondent", ]
	respondent <- data.frame(
		hhid = paste0("PHL-", respondent$farmerid),
		age = as.numeric(respondent$age),
		sex = tolower(respondent$sex),
		education_years = as.numeric(respondent$educyear),
		farming_experience = as.numeric(respondent$farmyrs)
	)
	respondent$education_years[respondent$education_years > 25] <- NA
	hh <- merge(hh, respondent, by="hhid", all.x=TRUE)

	own <- tolower(r2$tenure)
	farm <- data.frame(
		hhid = paste0("PHL-", r2$farmerid),
		farmland_owned = ifelse(own %in% "owned", as.numeric(r2$area), 0),
		farmland_rentedin = ifelse(own %in% c("sharedcrop", "mortgaged-in", "leasehold"), as.numeric(r2$area), 0)
	)
	farm <- aggregate(. ~ hhid, farm, sum)
	hh <- merge(hh, farm, by="hhid", all.x=TRUE)

	geo <- data.frame(
		district = c("Famy", "Mabitac", "Majayjay", "Santa Maria", "Siniloan"),
		adm1 = "Laguna",
		adm2 = c("Famy", "Mabitac", "Majayjay", "Santa Maria", "Siniloan"),
		longitude = c(121.4482, 121.429, 121.4729, 121.4286, 121.4463),
		latitude = c(14.4376, 14.4259, 14.1463, 14.4719, 14.4216),
		geo_uncertainty = c(5000, 7000, 7000, 8000, 6000),
		geo_source = "GeoNames"
	)
	hh <- merge(hh, geo, by="district", all.x=TRUE)
	hh$district <- NULL
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	## share of the harvest that was sold, by household
	uses <- c("soldloc", "seedsloc", "feedsloc", "paymentloc", "foodloc", "futureuseloc", "otherusesloc")
	sales <- data.frame(hhid=paste0("PHL-", r5$farmerid), crop="rice", lapply(r5[uses], as.numeric))
	sales$total <- rowSums(sales[uses])
	sales <- aggregate(sales[, c("total", "soldloc")], sales[, c("hhid", "crop")], sum)
	sales$percentage_sold <- ifelse(sales$total > 0, 100 * sales$soldloc / sales$total, NA)
	d <- merge(d, sales[, c("hhid", "crop", "percentage_sold")], by=c("hhid", "crop"), all.x=TRUE)

	## seed source, by household, season and variety
	src <- data.frame(
		vid = tolower(paste0("PHL-", r9$farmerid, " ", r9$season, " ", gsub("[ -]", "", r9$variety))),
		seed_source = tolower(trimws(r9$source))
	)
	src$seed_source <- c("co-farmer"="other farmer", "seed grower"="seed grower", "da"="government", "owned"="own", "irri"="IRRI", "exchange"="exchange", 
		"sl agritech"="SL Agritech", "ffs"="farmer field school", "thresher owner"="thresher owner")[src$seed_source]
	src <- src[!duplicated(src$vid), ]
	d <- merge(d, src, by="vid", all.x=TRUE)

	## dates. Only months were recorded
	months <- (d$harvestmonth - d$plantmonth) %% 12
	ok <- months %in% 2:7
	pyear <- d$year + (d$plantmonth < d$first)
	hyear <- pyear + (d$harvestmonth < d$plantmonth)
	# harvested before the interview
	i <- which(ok & !is.na(d$interview_date) & sprintf("%d-%02d", as.integer(hyear), d$harvestmonth) > substr(d$interview_date, 1, 7))
	pyear[i] <- pyear[i] - 1
	hyear[i] <- hyear[i] - 1
	d$harvest_date <- ifelse(ok, sprintf("%d-%02d", as.integer(hyear), d$harvestmonth), NA)
	d$planting_date <- ifelse(ok, sprintf("%d-%02d", as.integer(pyear), d$plantmonth), as.character(d$year))
	d$planting_week[!ok] <- NA
	d$harvest_week[!ok] <- NA
	d$survey_year <- 2013L

	## values that cannot be right
	d$yield[d$production %in% 0 & !(d$stress %in% "flood")] <- NA
	d$yield[which((d$production > 0 & d$yield < 100) | d$yield > 14000)] <- NA
	d$seed_rate[d$seed_rate > 600] <- NA
	d$crop_price <- ifelse(is.na(d$crop_price), d$big_price, d$crop_price)
	d$crop_price[d$crop_price == 0] <- NA

	d$country <- "Philippines"
	d$currency <- "PHP"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- TRUE
	d$field_id <- paste(d$parcel, d$plot, sep="-")
	i <- !is.na(d$subplot)
	d$field_id[i] <- paste(d$field_id, d$subplot, sep="-")[i]

	drop <- c("crop_label", "season_label", "rid", "vid", "parcel", "plot", "subplot", "comment", "use_comment", "production", "big_price", 
		"plantmonth", "harvestmonth", "source", "soil", "wet_irrigated", "dry_irrigated", "year", "first")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

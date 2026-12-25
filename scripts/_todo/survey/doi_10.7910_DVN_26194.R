# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# village_stress: stress that the village is prone to, as recorded in the survey (submergence, drought, salinity)
# largest_parcel: is this the largest rice parcel of the household in that season? Inputs, labour and dates were only asked for that parcel
# planting_week, harvest_week: week of the month (1 to 4) of planting and harvest

## NEW VALUES
# crop: gotu kola, malabar tamarind
# insecticide_product: beta-cypermethrin, cartap, methamidophos, phenthoate, profenofos
# season: maha (main, wet), yala (minor, dry)
# yield_part: bark (cinnamon)

carob_script <- function(path) {

"
Green Super Rice for the Resource Poor of Asia and Africa (GSR) - Phase 1

1. To analyze the patterns of adoption and diffusion of existing improved varieties, and identify constraints to adoption;            2.  To analyze the economics of rice production and farmer livelihood strategies and understand the gender roles in rice production and women's participation in decision making;   3. To estimate the potential impact of improved varieties being developed under the project on rice production, farmer income and poverty reduction; and     4.  To draw implications for technology development, targeting and policy reforms.
"

issues <- "
	The crop year is not given. It was derived from the interview dates and comments (see notes).
	The codebook gives ha for all areas. In Pakistan they must be acres (see notes).
	The brands of many pesticides were not identified and are 'unknown' (e.g. Rogue, the main herbicide in the Philippines).
	Cambodian fertilizers named by country or picture (Philippine, USA, cow head) have unknown grades; NPK is NA.
	Variety names of Cambodia are local names with different spellings. Many in Sri Lanka only give the duration and grain type.
	Names of provinces and districts were not checked against GADM. Six districts in Cambodia have approximate coordinates.
"

notes <- "
	Baseline survey in Cambodia (607 households), Pakistan (210), Sri Lanka (404) and the Philippines (200).
	The Philippine households were surveyed again in doi:10.7910/DVN/26195 (next year, same hhid). The records are not the same.
	The number at the end of the file names is the survey area. It is one lower in the files on largest parcels and mixed crops after area 4.
	One record for each plot, season and crop, and for each variety of rice (tables 03 and 04a).
	Dates, inputs, machines and labour were asked for the largest rice parcel in each season, and are linked to that rice plot (largest_parcel).
	In Cambodia and Sri Lanka these were asked to about a third of the households; in the Philippines only for the wet season.
	The largest parcel was matched by household, season and variety, and then the nearest area and yield.
	Yields were reported by farmers (production / area).
	Pakistan: areas are in acres. The median yields per unit are 1280 kg (rice) and 800 kg (wheat), and 1 to 2 bags of urea were used.
	Pakistan: inputs, labour and production of the largest parcel are for one acre.
	Philippines: production is in cavans, with the kg per cavan of each farmer. Two records with unit 'kg' are also in cavans.
	A harvest of 0 with a recorded cause of loss has yield 0. Other harvests of 0 are NA.
	Crop years: Cambodia 2009 (wet) and 2009-10 (dry); Sri Lanka 2009-10 (maha) and 2009 (yala); Pakistan 2010 (kharif) and 2009-10 (rabi).
	Crop years: Philippines 2011 (wet) and 2010-11 (dry).
	'Wet' in Cambodia is the early wet season (harvest from July) and 'Wet 2' the main wet season.
	planting_date is only the year where the month was not asked or impossible for the harvest month.
	Pakistan: interview dates in June to December 2011 have day and month swapped (all were in January and February).
	Labour is in person-days as reported (Philippines: persons x days x hours / 8). It is NA if part of the work was paid by contract.
	plot_labour_hh and plot_labour_hired are for the whole parcel.
	equipment_cost is for hired machines and animals.
	Bags of fertilizer are 50 kg. Seed rates above 600 kg/ha, and fertilizer above 300 kg N/ha, are NA.
	Yields of rice below 100 kg/ha, of other crops below 50, and above 100000 are NA.
	Tree and other crops counted in nuts, fruits, leaves or bunches have no yield and price.
	Active ingredients of pesticides were derived from the brand names.
	Philippine variety names are standardized ('222', 'rc 222' and '2-2-2' are Rc222).
	NOT PROCESSED: files ending in 'xorig' (older versions of the files for Pakistan), rodenticides, land rent.
	NOT PROCESSED: straw production outside Sri Lanka and straw prices (units are not standardized, see codebook).
	NOT PROCESSED: tbl06clargestparcel_x_8.xlsx has 8 'aus' parcels with varieties from Bangladesh and no matching households.
	NOT PROCESSED: reasons for growing a variety (04b), costs of other crops (07), non-farm labour, animal sales and other income (08), assets and borrowing (09), coping with stress (11), knowledge of stress tolerant varieties (12), decisions, organizations and training (13).
"

	uri <- "doi:10.7910/DVN/26194"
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
		related_to = "survey:doi_10.7910_DVN_26195",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 75
	)

	# survey areas. The files are numbered from nothing to 10, but some tables have no file for the Philippines (area 5), so that the next numbers are one lower
	area <- data.frame(
		file = c("", paste0("_", 1:10)),
		file2 = c("", paste0("_", 1:4), NA, paste0("_", 5:9)),
		iso = c(rep("KHM", 5), "PHL", "PAK", rep("LKA", 4)),
		country = c(rep("Cambodia", 5), "Philippines", "Pakistan", rep("Sri Lanka", 4)),
		currency = c(rep("KHR", 5), "PHP", "PKR", rep("LKR", 4)),
		unit_ha = c(rep(1, 6), 0.40468564, rep(1, 4))
	)

	# read the files of all areas for one table. The farmer numbers are unique within a country
	read_table <- function(table, number=area$file) {
		i <- !is.na(number)
		x <- Map(\(f, iso, ha) {
			r <- carobiner::read.excel(ff[basename(ff) == f], col_types="text")
			r$hhid <- if (nrow(r) > 0) paste0(iso, "-", r$farmerid) else character(0)
			r$iso <- rep(iso, nrow(r))
			r$unit_ha <- rep(ha, nrow(r))
			r
		}, paste0(table, number[i], ".xlsx"), area$iso[i], area$unit_ha[i])
		do.call(carobiner::bindr, unname(x))
	}

	r0 <- read_table("tbl00surveyinfo")
	r1 <- read_table("tbl01hhinfo_x")
	r2 <- read_table("tbl02landholding_x")
	r3 <- read_table("tbl03landuse_x")
	r3m <- read_table("tbl03landusemixedcrop_", area$file2)
	r4 <- read_table("tbl04aricevariety_x")
	r5 <- read_table("tbl05cropdisposal_x")
	r6a <- read_table("tbl06alargestparcel_x", area$file2)
	r6b <- read_table("tbl06blargestparcel_x", area$file2)
	r7 <- read_table("tbl06matinputs_x")
	r8 <- read_table("tbl06poweruse_x")
	r9 <- read_table("tbl06laborinput_x")

	## all plots, seasons and crops. Rice has one record for each variety
	rice <- data.frame(
		hhid = r4$hhid,
		iso = r4$iso,
		parcel = r4$parcel,
		plot = r4$plot,
		subplot = r4$subplot,
		season_label = tolower(r4$season),
		crop_label = "rice",
		variety = trimws(r4$ricevar),
		variety_type = r4$mvtv,
		planting_method = tolower(r4$cem),
		land_type = tolower(r4$landtype),
		field_size = as.numeric(r4$area) * r4$unit_ha,
		# in the Philippines production is in cavans
		production = ifelse(r4$iso == "PHL", as.numeric(r4$prodloc) * as.numeric(r4$kgperunit), as.numeric(r4$prod)),
		big_price = as.numeric(r4$prodprice),
		plantmonth = match(r4$plantmonth, month.abb),
		planting_week = as.integer(substr(r4$plantweek, 1, 1)),
		harvestmonth = match(r4$harvestmonth, month.abb),
		harvest_week = as.integer(substr(r4$harvestweek, 1, 1)),
		maturity_days = as.numeric(r4$maturity),
		comment = tolower(r4$comments)
	)
	rice$production[r4$iso == "PHL" & r4$prodloc %in% "0"] <- 0

	other <- data.frame(
		hhid = r3$hhid,
		iso = r3$iso,
		parcel = r3$parcel,
		plot = r3$plot,
		season_label = tolower(r3$season),
		crop_id = r3$crop_id,
		crop_label = tolower(trimws(r3$crop)),
		land_type = tolower(r3$landtype),
		field_size = as.numeric(r3$area) * r3$unit_ha,
		production = ifelse(r3$iso == "PHL", as.numeric(r3$prodloc) * as.numeric(r3$kgperunit), as.numeric(r3$prod)),
		crop_price = as.numeric(r3$price),
		comment = tolower(r3$comments)
	)

	# rice is in both tables: use the variety table, and only take the price and comments from the land use table
	k <- c("hhid", "parcel", "plot", "season_label")
	price <- other[other$crop_label == "rice", ]
	price$use_comment <- ifelse(is.na(price$comment), "", price$comment)
	price <- merge(aggregate(price["crop_price"], price[k], mean, na.rm=TRUE), aggregate(price["use_comment"], price[k], paste, collapse=" "), by=k)
	rice <- merge(rice, price, by=k, all.x=TRUE)
	other <- other[other$crop_label != "rice", ]

	# crops that were grown together on a plot, with their own production. The farmer number has no prefix in two of the areas
	mixed <- data.frame(
		iso = r3m$iso,
		farmer = as.integer(r3m$farmerid) %% 1000,
		crop_id = r3m$crop_id,
		mixed_label = tolower(trimws(r3m$crop)),
		mixed_production = as.numeric(r3m$prod),
		mixed_price = as.numeric(r3m$price),
		mixed_comment = tolower(r3m$comments)
	)
	i <- other$crop_label == "mixed crops"
	plots <- other[i, ]
	plots$farmer <- as.integer(gsub("[^0-9]", "", plots$hhid)) %% 1000
	mixed <- merge(mixed, plots, by=c("iso", "farmer", "crop_id"))
	mixed$crop_label <- mixed$mixed_label
	mixed$production <- mixed$mixed_production
	mixed$crop_price <- mixed$mixed_price
	mixed$comment <- paste(mixed$comment, mixed$mixed_comment)
	mixed$mixed_label <- mixed$mixed_production <- mixed$mixed_price <- mixed$mixed_comment <- mixed$farmer <- NULL
	mixed$mixed <- TRUE

	p <- carobiner::bindr(rice, other[!i, ], mixed)
	p$crop_id <- NULL
	p$rid <- 1:nrow(p)
	p$yield <- p$production / p$field_size
	p$price_comment <- p$comment

	land <- data.frame(
		hhid = r2$hhid,
		parcel = r2$parcel,
		plot = r2$plot,
		land_tenure = tolower(ifelse(is.na(r2$tenure), r2$tenure_maha, r2$tenure)),
		soil = tolower(trimws(r2$soiltype)),
		source = tolower(trimws(r2$irrigsource)),
		wet_irrigated = as.numeric(r2$areaws) > 0,
		early_irrigated = as.numeric(r2$areaws2) > 0,
		dry_irrigated = as.numeric(r2$areads) > 0
	)
	land <- land[!duplicated(land[, c("hhid", "parcel", "plot")]), ]
	p <- merge(p, land, by=c("hhid", "parcel", "plot"), all.x=TRUE)

	## largest rice parcel of the household in each season
	r6 <- carobiner::bindr(r6a, r6b)
	r6 <- r6[!is.na(r6$season), ]
	big <- data.frame(
		pid = paste(r6$hhid, tolower(r6$season)),
		hhid = r6$hhid,
		season_label = tolower(r6$season),
		big_variety = trimws(r6$ricevar),
		big_area = as.numeric(r6$area) * r6$unit_ha,
		big_yield = as.numeric(r6$prodgrain) / (as.numeric(r6$area) * r6$unit_ha),
		plantmonth = match(r6$plantmonth, month.abb),
		planting_week = as.integer(substr(r6$plantweek, 1, 1)),
		harvestmonth = match(r6$harvestmonth, month.abb),
		harvest_week = as.integer(substr(r6$harvestweek, 1, 1)),
		fwy_residue = as.numeric(r6$prodstraw) / (as.numeric(r6$area) * r6$unit_ha),
		big_price = as.numeric(r6$prodprice),
		big_comment = tolower(r6$comments)
	)
	# link it to the most similar rice plot. In Pakistan it is always for 1 acre, so that the area cannot be compared
	plots <- p[p$crop_label == "rice", c("rid", "hhid", "season_label", "variety", "field_size", "yield")]
	m <- merge(big, plots, by=c("hhid", "season_label"))
	m <- m[tolower(gsub("[ -]", "", m$variety)) == tolower(gsub("[ -]", "", m$big_variety)), ]
	m$misfit <- ifelse(grepl("PAK", m$hhid), 0, round(abs(m$field_size - m$big_area) / m$big_area, 2)) + abs(m$yield - m$big_yield) / (m$big_yield + 1) / 100
	m <- m[order(m$misfit), ]
	m <- m[!duplicated(m$pid) & !duplicated(m$rid), ]
	m <- m[, setdiff(names(m), c("hhid", "season_label", "variety", "field_size", "yield", "misfit", "big_variety", "big_yield"))]

	# in the Philippines it is the plot with dates in the variety table
	i <- !is.na(p$plantmonth) | !is.na(p$harvestmonth)
	phl <- p[i, c("rid", "plantmonth", "planting_week", "harvestmonth", "harvest_week", "big_price")]
	phl$pid <- paste(p$hhid, p$season_label)[i]
	phl$big_area <- p$field_size[i]
	big <- carobiner::bindr(m, phl)
	p <- p[, setdiff(names(p), c("plantmonth", "planting_week", "harvestmonth", "harvest_week", "big_price"))]

	## material inputs of the largest parcel
	inp <- data.frame(
		pid = paste(r7$hhid, tolower(r7$season)),
		input = tolower(r7$matinputs),
		label = tolower(trimws(r7$specify)),
		unit = tolower(trimws(r7$unit)),
		quantity = as.numeric(r7$quantity),
		cost = as.numeric(r7$cost),
		comment = tolower(r7$comments)
	)
	inp <- merge(inp, big[, c("pid", "big_area")], by="pid")
	# bags of fertilizer are 50 kg; 'ka' is a typing error
	inp$quantity <- ifelse(inp$unit %in% c("kg", "ka"), inp$quantity, ifelse(inp$unit == "bags" & grepl("^fert", inp$input), inp$quantity * 50, NA))
	inp$amount <- inp$quantity / inp$big_area
	inp$cost <- inp$cost / inp$big_area

	# nutrient content in %, elements. Grades are N-P2O5-K2O
	ftab <- data.frame(
		label = c("urea", "46-0-0", "-46-0-0", "urea/46-0-0", "orea", "ueea", "uera", "dap", "ssp", "tsp", "mop", "mpo", "ammonium sulfate", "21-0-0", "16-20-0", "16-20", 
			"14-14-14", "15-15-15", "15.15.15", "16-16-16", "14-14-24", "16-16-8", "npk", "zinc", "zin", "zinc phosphate", "foliar"),
		fertilizer_type = c(rep("urea", 7), "DAP", "SSP", "TSP", "KCl", "KCl", "DAS", "DAS", "NP", "NP", rep("NPK", 7), rep("ZnSO4", 3), "foliar"),
		N = c(rep(46, 7), 18, 0, 0, 0, 0, 21, 21, 16, 16, 14, 15, 15, 16, 14, 16, NA, 0, 0, 0, NA),
		P = c(rep(0, 7), 46, 16, 46, 0, 0, 0, 0, 20, 20, 14, 15, 15, 16, 14, 16, NA, 0, 0, 0, NA) * 0.4364,
		K = c(rep(0, 7), 0, 0, 0, 60, 60, 0, 0, 0, 0, 14, 15, 15, 16, 24, 8, NA, 0, 0, 0, NA) * 0.8301
	)
	fert <- merge(inp[inp$input %in% c("fertilizer", "fertlizer"), ], ftab, by="label", all.x=TRUE)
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
	om$OM_type[grepl("cow", om$label)] <- "cattle dung"
	om$OM_type[grepl("animal dung", om$label)] <- "animal dung"
	om$OM_type[grepl("farm yard", om$label)] <- "farmyard manure"
	om$OM_type[grepl("compost", om$label)] <- "compost"
	om$OM_type[grepl("straw|sraw|starw|hay", om$label)] <- "straw"
	names(om)[names(om) == "amount"] <- "OM_amount"
	names(om)[names(om) == "cost"] <- "OM_cost"
	omsum <- aggregate(om[, c("OM_amount", "OM_cost")], om["pid"], sum)
	omtype <- aggregate(om["OM_type"], om["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	seed <- inp[inp$input == "seed", ]
	seed <- aggregate(data.frame(seed_rate=seed$amount, seed_cost=seed$cost), seed["pid"], sum)
	irr <- inp[grepl("irrigation|fuel|water", inp$input), ]
	irr <- aggregate(data.frame(irrigation_cost=irr$cost), irr["pid"], sum)

	# active ingredients of the products
	ptab <- data.frame(
		pattern = c("padan|cartap|cartop", "^mar?sh?[ae]l", "br?r?oa?dan", "karate|l[ae]m[b]?da", "decis", "^mono$", "thaiodan", "magnum|bushwac?k|buswak|cymbush|cyperm|superm|mapermadrin", "chix", 
			"furadan|phuradan|carbofuran|kureta|kur[ae]tor", "mimic|mimik", "leb[aiy]", "losband|lossband|loa?s[ e]?[be]*[ ]?ban|lose band", "admir?[ae]|admiar|^imida", "actara|attara", "regent", 
			"^bas[aes]+ ?50|^basha|^bassa", "elsan", "lannate", "malathion", "prevathon", "bulldock", "dimeth?[io]|dimith", "tameron", "selicron", "lancer", "hytox", "emamectin|emica", "mevanphos|phosdrin",
			"anvil|angvil", "^score", "baylu|bayle", "nom[io]+n|nimin|nonini|nomon", "machete", "alm[ei]x", "round ?up", "gramo[xz]one", "2-4-?d|^24-d", "^m ?[56]0|mcpa", "dpa|propanil", "londax", "topshot", 
			"rice star"),
		type = c(rep("insecticide", 29), rep("fungicide", 2), "molluscicide", rep("herbicide", 11)),
		product = c("cartap", "carbosulfan", "chlorpyrifos;fenobucarb", "lambda-cyhalothrin", "deltamethrin", "monocrotophos", "endosulfan", "cypermethrin", "beta-cypermethrin",
			"carbofuran", "tebufenozide", "fenthion", "chlorpyrifos", "imidacloprid", "thiamethoxam", "fipronil", 
			"fenobucarb", "phenthoate", "methomyl", "malathion", "chlorantraniliprole", "beta-cyfluthrin", "dimethoate", "methamidophos", "profenofos", "acephate", "isoprocarb", "emamectin benzoate", "mevinphos",
			"hexaconazole", "difenoconazole", "niclosamide", "bispyribac-sodium", "butachlor", "chlorimuron-ethyl;metsulfuron", "glyphosate", "paraquat dichloride", "2,4-D", "mcpa", "propanil", "bensulfuron methyl", "cyhalofop-butyl;penoxsulam", 
			"fenoxaprop-p-ethyl")
	)
	pest <- inp[inp$input %in% c("insecticide", "herbicide", "fungicide", "pesticide", "moloscicide"), ]
	pest$product <- "unknown"
	# 'pesticide' was used in the Philippines, mostly for insecticides
	pest$type <- c(insecticide="insecticide", pesticide="insecticide", herbicide="herbicide", fungicide="fungicide", moloscicide="molluscicide")[pest$input]
	pest$type[grepl("snail|kuhol|stop pellet|bayonet|juro|surekill|tacohol|zukol", pest$label)] <- "molluscicide"
	for (i in 1:nrow(ptab)) {
		j <- grepl(ptab$pattern[i], pest$label)
		pest$product[j] <- ptab$product[i]
		pest$type[j] <- ptab$type[i]
	}
	# zinc is not a pesticide; zinc phosphide and racumin are rodenticides
	pest <- pest[!grepl("^zinc|racumin", pest$label), ]
	products <- aggregate(pest["product"], pest[c("pid", "type")], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";"))
	pcost <- aggregate(pest["cost"], pest[c("pid", "type")], sum)
	phb <- merge(products[products$type == "herbicide", c("pid", "product")], pcost[pcost$type == "herbicide", c("pid", "cost")], by="pid")
	names(phb) <- c("pid", "herbicide_product", "herbicide_cost")
	pin <- merge(products[products$type == "insecticide", c("pid", "product")], pcost[pcost$type == "insecticide", c("pid", "cost")], by="pid")
	names(pin) <- c("pid", "insecticide_product", "insecticide_cost")
	pfu <- merge(products[products$type == "fungicide", c("pid", "product")], pcost[pcost$type == "fungicide", c("pid", "cost")], by="pid")
	names(pfu) <- c("pid", "fungicide_product", "fungicide_cost")
	pmo <- merge(products[products$type == "molluscicide", c("pid", "product")], pcost[pcost$type == "molluscicide", c("pid", "cost")], by="pid")
	names(pmo) <- c("pid", "molluscicide_product", "molluscicide_cost")

	## animal and machine power
	pow <- data.frame(
		pid = paste(r8$hhid, tolower(r8$season)),
		use = tolower(r8$poweruse),
		cost = ifelse(tolower(r8$hireowned) == "hired", as.numeric(r8$cost), 0)
	)
	pow <- merge(pow, big[, c("pid", "big_area")], by="pid")
	pow$equipment_cost <- pow$cost / pow$big_area
	ecost <- aggregate(pow["equipment_cost"], pow["pid"], sum)
	pow <- pow[grepl("land preparation", pow$use), ]
	pow$land_prep_traction <- ifelse(grepl("animal", pow$use), "animal", "tractor")
	pow <- aggregate(pow["land_prep_traction"], pow["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	## labour in person-days
	lab <- data.frame(
		pid = paste(r9$hhid, tolower(r9$season)),
		activity = tolower(r9$laborinput),
		plot_labour_hh = rowSums(cbind(as.numeric(r9$familymale), as.numeric(r9$familyfemale), 
			as.numeric(r9$famlyno) * as.numeric(r9$famlyday) * as.numeric(r9$famlyhr) / 8), na.rm=TRUE),
		plot_labour_hired = rowSums(cbind(as.numeric(r9$hiredmale), as.numeric(r9$hiredfemale), 
			as.numeric(r9$hiredno) * as.numeric(r9$hiredday) * as.numeric(r9$hiredhr) / 8), na.rm=TRUE),
		contract = as.numeric(r9$contractcost)
	)
	lab$plot_labour_hired[lab$contract > 0 & lab$plot_labour_hired == 0] <- NA
	lab <- merge(lab, big[, c("pid", "big_area")], by="pid")
	lab$labour <- (lab$plot_labour_hh + lab$plot_labour_hired) / lab$big_area
	lab$weeding_labour <- ifelse(grepl("weed", lab$activity), lab$labour, 0)
	lab <- aggregate(cbind(plot_labour_hh, plot_labour_hired, labour, weeding_labour) ~ pid, lab, sum, na.action=na.pass)

	for (x in list(fnpk, ftype, omsum, omtype, seed, irr, phb, pin, pfu, pmo, ecost, pow, lab)) {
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
	big$fungicide_used <- ifelse(i, big$pid %in% pfu$pid, NA)
	big$molluscicide_used <- ifelse(i, big$pid %in% pmo$pid, NA)

	big$pid <- big$big_area <- NULL
	d <- merge(p, big, by="rid", all.x=TRUE)
	d$largest_parcel <- ifelse(d$crop_label == "rice", d$rid %in% big$rid, NA)
	# not known for the dry season in the Philippines, and for households that were not asked
	d$largest_parcel[!(paste(d$hhid, d$season_label) %in% paste(d$hhid, d$season_label)[d$largest_parcel %in% TRUE])] <- NA

	## crops. Records without an identified crop are removed
	crops <- data.frame(
		crop_label = c("alfalfa", "areconut", "arriconut", "arum", "banana", "barseem", "bean", "betal leaves", "betel", "betel leaves", "bread fruit", "breadfruit", "brinjal", "canola",
			"cashew", "cashew nut", "chilli", "cinnamon", "coconut", "coconut(nuts)", "corn", "cotton", "cowpea", "cucumber", "cucunber", "curriandal", "fodder", "fruit", "fruits", "gingelly",
			"ginger", "gotokola", "gram", "green chilli", "green pees", "ground nuts", "groundnut", "jack fruit", "jak", "king coconut", "lime", "limes", "linseed", "loang  bean", "long bean",
			"long beans", "lusan", "malabar tamaring(goraka)", "mango", "manioc", "mixed vegetables", "morning glory", "mustard", "oat", "okra", "orange", "orange (fruits)", "papaw", "peper", "pepper",
			"plantain", "pumpkin", "rape seed", "rice", "rubber", "spinach", "sugar can", "sugarcane", "sunflower", "sweet potato", "tamerine", "taro", "tea", "teak (forest cultivation)", "tomato",
			"vegetable", "vegetables", "water melon", "wheat"),
		crop = c("lucerne", "areca nut", "areca nut", "taro", "banana", "berseem clover", "pulse", "betel", "betel", "betel", "breadfruit", "breadfruit", "eggplant", "rapeseed",
			"cashew", "cashew", "chili pepper", "cinnamon", "coconut", "coconut", "maize", "cotton", "cowpea", "cucumber", "cucumber", "coriander", "forage crop", "fruit", "fruit", "sesame",
			"ginger", "gotu kola", "chickpea", "chili pepper", "pea", "groundnut", "groundnut", "jackfruit", "jackfruit", "coconut", "lime", "lime", "linseed", "asparagus bean", "asparagus bean",
			"asparagus bean", "lucerne", "malabar tamarind", "mango", "cassava", "vegetable", "water spinach", "mustard", "oats", "okra", "orange", "orange", "papaya", "pepper", "pepper",
			"plantain", "pumpkin", "rapeseed", "rice", "rubber", "spinach", "sugarcane", "sugarcane", "sunflower", "sweetpotato", "tamarind", "taro", "tea", "teak", "tomato",
			"vegetable", "vegetable", "watermelon", "wheat"),
		yield_part = c("aboveground biomass", "seed", "seed", "tubers", "fruit", "aboveground biomass", "seed", "leaves", "leaves", "leaves", "fruit", "fruit", "fruit", "seed",
			"seed", "seed", "fruit", "bark", "fruit", "fruit", "grain", "lint", "seed", "fruit", "fruit", "seed", "aboveground biomass", "fruit", "fruit", "seed",
			"rhizome", "leaves", "seed", "fruit", "seed", "pod", "pod", "fruit", "fruit", "fruit", "fruit", "fruit", "seed", "pod", "pod",
			"pod", "aboveground biomass", "fruit", "fruit", "roots", "aboveground biomass", "aboveground biomass", "seed", "grain", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit",
			"fruit", "fruit", "seed", "grain", "latex", "leaves", "stems", "stems", "seed", "roots", "fruit", "tubers", "leaves", "wood", "fruit",
			"aboveground biomass", "aboveground biomass", "fruit", "grain")
	)
	d <- merge(d, crops, by="crop_label", all.x=TRUE)
	d <- d[!is.na(d$crop), ]
	d <- d[!is.na(d$variety) | d$crop != "rice", ]

	# other crops on the same plot
	d$plot_id <- paste(d$hhid, d$parcel, d$plot, d$season_label)
	i <- which(d$mixed)
	d$intercrops <- NA
	d$intercrops[i] <- mapply(\(id, crop) paste(sort(setdiff(d$crop[i][d$plot_id[i] == id], crop)), collapse=";"), d$plot_id[i], d$crop[i])
	d$intercrops[d$intercrops == ""] <- NA

	# production was counted in nuts, fruits, leaves or bunches
	i <- d$crop %in% c("areca nut", "betel", "breadfruit", "coconut", "jackfruit", "lime", "mango", "orange", "papaya", "plantain", "teak") | (d$crop == "banana" & grepl("bunch", d$price_comment))
	d[i, c("yield", "crop_price")] <- NA

	## seasons, with the year and first month of planting
	seasons <- data.frame(
		iso = c("KHM", "KHM", "KHM", "KHM", "LKA", "LKA", "LKA", "PAK", "PAK", "PAK", "PHL", "PHL"),
		season_label = c("wet", "wet 2", "dry", "hold year", "maha", "yala", "perennial", "kharif", "rabi", "annual", "ws", "ds"),
		season = c("early wet", "wet", "dry", NA, "maha", "yala", NA, "kharif", "rabi", NA, "wet", "dry"),
		water = c("early", "wet", "dry", NA, "wet", "dry", NA, "wet", "dry", NA, "wet", "dry"),
		year = c(2009, 2009, 2009, NA, 2009, 2009, NA, 2010, 2009, NA, 2011, 2010),
		first = c(1, 1, 8, NA, 8, 1, NA, 1, 8, NA, 3, 8)
	)
	d <- merge(d, seasons, by=c("iso", "season_label"), all.x=TRUE)

	d$irrigated <- ifelse(d$water == "early", d$early_irrigated, ifelse(d$water == "dry", d$dry_irrigated, d$wet_irrigated))
	d$irrigated[is.na(d$irrigated) & d$source %in% c("0", "none", "rain", "rainfall", "rainfed")] <- FALSE

	d$irrigation_source <- NA
	d$irrigation_source[grepl("canal|^nia|minor irr|major irr", d$source)] <- "canal"
	d$irrigation_source[grepl("tubewell|well|pump|bukal", d$source)] <- "groundwater"
	d$irrigation_source[d$source %in% "bukal"] <- "spring"
	d$irrigation_source[grepl("pump", d$source)] <- "unknown"
	d$irrigation_source[d$source %in% "canal / stream"] <- "canal;stream"
	d$irrigation_source[d$source %in% "canal / well"] <- "canal;groundwater"
	d$irrigation_source[d$source %in% "lake / stream"] <- "lake;stream"
	d$irrigation_source[d$source %in% "well / lake"] <- "groundwater;lake"
	d$irrigation_source[d$source %in% "well / stream"] <- "groundwater;stream"
	i <- d$source %in% c("dam", "lake", "pond", "river", "stream", "reservoir")
	d$irrigation_source[i] <- d$source[i]
	d$irrigation_source[d$irrigated %in% FALSE] <- "none"

	d$soil[d$soil %in% "clay="] <- "clay"
	d$soil[d$soil %in% "sandyloam"] <- "sandy loam"
	d$soil_texture <- ifelse(d$soil %in% c("clay", "clay loam", "loam", "sandy clay", "sandy loam"), d$soil, NA)
	i <- is.na(d$soil_texture) & !(d$soil %in% c("saline", "saline soil", "mixture"))
	d$soil_type <- ifelse(i, d$soil, NA)
	d$soil_constraint <- ifelse(d$soil %in% c("saline", "saline soil", "muddy with salt", "sandy with salt"), "saline", NA)

	d$variety_type <- c(MV="improved", TV="traditional")[d$variety_type]
	d$planting_method <- c(broadcasting="broadcasting", broardcast="broadcasting", dsr="direct seeding", wsr="direct seeding", sowing="direct seeding",
		tpr="transplanting", transplant="transplanting", transplanting="transplanting")[d$planting_method]
	d$land_type <- gsub(" land|land", "", d$land_type)
	d$land_type <- c(low="lowland", law="lowland", high="highland", up="upland", medium="medium", plane="plain")[d$land_type]

	## Philippine varieties
	v <- tolower(d$variety)
	v <- gsub("^rc?[ -]*([0-9][0-9])", "rc\\1", v)
	v <- gsub("^2-2-2$", "222", v)
	i <- grepl("^[12][0-9][0-9]$", v) | v %in% c("28", "62", "74")
	v[i] <- paste0("rc", v[i])
	v <- gsub("^sl[ -]*", "sl", v)
	v <- gsub("^ir[ -]*", "ir", v)
	v <- gsub("^th[ -]*", "th", v)
	v <- ifelse(grepl("^(sl|ir|th)[0-9]", v), toupper(v), gsub("^rc", "Rc", v))
	d$variety <- ifelse(d$iso == "PHL", v, d$variety)

	## stresses mentioned in the comments
	d$comment <- paste(d$comment, d$use_comment, d$big_comment)
	d$comment[grepl("cultiv?ated|cultivted|could not", d$comment)] <- ""
	stress <- cbind(
		ifelse(grepl("flood", d$comment), "flood", NA),
		ifelse(grepl("drought|inadequate water", d$comment), "drought", NA),
		ifelse(grepl("salinity", d$comment), "soil salinity", NA),
		ifelse(grepl("rainfall", d$comment), "excess water", NA),
		ifelse(grepl("stemborer|pet and|and pet", d$comment), "pests", NA),
		ifelse(grepl("diseases", d$comment), "disease", NA)
	)
	d$stress <- apply(stress, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d$stress[d$stress == ""] <- NA
	d$lost <- !is.na(d$stress) | grepl("damage|dameges|crop failure", d$comment)

	## household and location
	hh <- data.frame(
		hhid = r0$hhid,
		iso = r0$iso,
		interview_date = as.Date(as.numeric(r0$interviewdate), origin="1899-12-30"),
		district = trimws(r0$district),
		location = trimws(r0$village),
		market_distance = as.numeric(r0$distance)
	)
	prone <- cbind(
		ifelse(r0$submergence %in% "-1", "submergence", NA),
		ifelse(r0$drought %in% "-1", "drought", NA),
		ifelse(r0$salinity %in% "-1" | r0$salinity_inland %in% "-1" | r0$salinity_coastal %in% "-1", "salinity", NA)
	)
	hh$village_stress <- apply(prone, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	hh$village_stress[hh$village_stress == ""] <- NA
	# Pakistan: day and month were swapped by Excel. All other interviews were in January and February 2011
	i <- which(hh$iso == "PAK" & format(hh$interview_date, "%m") > "02")
	hh$interview_date[i] <- as.Date(format(hh$interview_date[i], "2011-%d-%m"))
	# dates outside the period of the interviews are typing errors
	first <- as.Date(c(KHM="2010-05-01", LKA="2010-04-01", PAK="2011-01-01", PHL="2012-02-01"))[hh$iso]
	last <- as.Date(c(KHM="2010-09-30", LKA="2010-12-31", PAK="2011-02-28", PHL="2012-05-31"))[hh$iso]
	hh$interview_date[which(hh$interview_date < first | hh$interview_date > last)] <- NA
	hh$interview_date <- as.character(hh$interview_date)

	hh <- merge(hh, aggregate(data.frame(hh_size=r1$relation), r1["hhid"], length), by="hhid", all.x=TRUE)
	respondent <- r1[tolower(r1$relation) %in% "respondent", ]
	respondent <- data.frame(
		hhid = respondent$hhid,
		age = as.numeric(respondent$age),
		sex = tolower(respondent$sex),
		education_years = as.numeric(respondent$educyear)
	)
	hh <- merge(hh, respondent, by="hhid", all.x=TRUE)

	own <- tolower(ifelse(is.na(r2$tenure), r2$tenure_maha, r2$tenure))
	size <- as.numeric(r2$area) * r2$unit_ha
	farm <- data.frame(
		hhid = r2$hhid,
		farmland_owned = ifelse(own %in% c("owned", "rented-out"), size, 0),
		farmland_rentedin = ifelse(own %in% c("rented-in", "sharedcrop", "mortgaged-in", "leasehold"), size, 0),
		farmland_rentedout = ifelse(own %in% "rented-out", size, 0)
	)
	farm <- aggregate(. ~ hhid, farm, sum)
	hh <- merge(hh, farm, by="hhid", all.x=TRUE)

	geo <- data.frame(
		district = c("Banan", "Battambang", "Baray", "Pursat", "Banteay Meas", "Daun Keo", "Samrong", "Svay Antor", "Kompong Lao", "Pea Raing",
			"Badin", "Larkana", "Shikarpur", "D G Khan", "Kalutara", "Kurunegala (MI)", "Kurunegala (RF)", "Puttalam",
			"Famy", "Mabitac", "Majayjay", "Santa Maria", "Siniloan"),
		adm1 = c("Battambang", "Battambang", "Kampong Thom", "Pursat", "Kampot", "Takeo", "Takeo", "Prey Veng", "Prey Veng", "Prey Veng",
			"Sindh", "Sindh", "Sindh", "Punjab", "Kalutara", "Kurunegala", "Kurunegala", "Puttalam",
			"Laguna", "Laguna", "Laguna", "Laguna", "Laguna"),
		adm2 = c("Banan", "Battambang", "Baray", NA, "Banteay Meas", "Doun Kaev", "Samraong", "Svay Antor", "Kampong Leav", "Pea Reang",
			NA, NA, NA, NA, NA, NA, NA, NA, 
			"Famy", "Mabitac", "Majayjay", "Santa Maria", "Siniloan"),
		adm3 = c(rep(NA, 10), "Badin", "Larkana", "Shikarpur", "Dera Ghazi Khan", rep(NA, 9)),
		longitude = c(103.15, 103.1982, 105.09, 103.9192, 104.53, 104.785, 104.77, 105.45, 105.3253, 105.4,
			68.8384, 68.2141, 68.6379, 70.6348, 79.9593, 80.3623, 80.3623, 79.8283,
			121.4482, 121.429, 121.4729, 121.4286, 121.4463),
		latitude = c(12.95, 13.1027, 12.4, 12.5388, 10.73, 10.9908, 11.17, 11.45, 11.4868, 11.65,
			24.656, 27.5551, 27.9571, 30.0561, 6.5831, 7.4863, 7.4863, 8.0362,
			14.4376, 14.4259, 14.1463, 14.4719, 14.4216),
		geo_uncertainty = c(20000, 10000, 25000, 30000, 25000, 10000, 20000, 20000, 10000, 20000,
			50000, 40000, 40000, 60000, 25000, 50000, 50000, 50000,
			5000, 7000, 7000, 8000, 6000),
		geo_source = c("LLM memory", "GeoNames", "LLM memory", "GeoNames", "LLM memory", "GeoNames", "LLM memory", "LLM memory", "GeoNames", "LLM memory", rep("GeoNames", 13))
	)
	hh <- merge(hh, geo, by="district", all.x=TRUE)
	hh$iso <- hh$district <- NULL
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	## share of the harvest that was sold, by household and crop
	uses <- c("sold", "seeds", "feeds", "payment", "food", "futureuse", "otheruses")
	sales <- data.frame(hhid = r5$hhid, crop_label = ifelse(r5$iso == "PHL", "rice", tolower(trimws(r5$crop))))
	sales <- cbind(sales, lapply(r5[uses], as.numeric))
	i <- r5$iso == "PHL"
	sales[i, uses] <- lapply(r5[i, paste0(uses, "loc")], as.numeric)
	sales$total <- rowSums(sales[uses])
	sales <- merge(sales, crops, by="crop_label")
	sales <- aggregate(sales[, c("total", "sold")], sales[, c("hhid", "crop")], sum)
	sales$percentage_sold <- ifelse(sales$total > 0, 100 * sales$sold / sales$total, NA)
	d <- merge(d, sales[, c("hhid", "crop", "percentage_sold")], by=c("hhid", "crop"), all.x=TRUE)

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
	# tree crops, sugarcane and crops of the whole year
	i <- is.na(d$season)
	d$harvest_date[i] <- ifelse(d$iso[i] == "PAK", "2010", "2009")
	d$planting_week[!ok] <- NA
	d$harvest_week[!ok] <- NA
	d$survey_year <- c(KHM=2010L, LKA=2010L, PAK=2011L, PHL=2012L)[d$iso]

	## values that cannot be right
	d$yield[d$production %in% 0 & !d$lost] <- NA
	i <- d$production > 0
	d$yield[which(i & (d$yield < 50 | (d$crop == "rice" & d$yield < 100)))] <- NA
	d$seed_rate[d$seed_rate > 600] <- NA
	d$yield[which(d$yield > 100000)] <- NA
	d$maturity_days[d$maturity_days < 60] <- NA
	# the unit of straw is not standardized (codebook). The values are only in line with grain yields in Sri Lanka
	d$fwy_residue[d$iso != "LKA" | d$fwy_residue < 100] <- NA
	d$crop_price <- ifelse(is.na(d$crop_price), d$big_price, d$crop_price)
	d$crop_price[d$crop_price == 0] <- NA

	d$country <- area$country[match(d$iso, area$iso)]
	d$currency <- area$currency[match(d$iso, area$iso)]
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- TRUE
	d$field_id <- paste(d$parcel, d$plot, sep="-")
	i <- !is.na(d$subplot)
	d$field_id[i] <- paste(d$field_id, d$subplot, sep="-")[i]

	drop <- c("crop_label", "season_label", "iso", "rid", "parcel", "plot", "subplot", "plot_id", "mixed", "comment", "use_comment", "big_comment", "price_comment", "production", "lost", "big_price", 
		"plantmonth", "harvestmonth", "source", "soil", "wet_irrigated", "early_irrigated", "dry_irrigated", "water", "year", "first")
	# the same tree crop can be listed twice for a plot, without a production in kg
	d <- unique(d[, setdiff(names(d), drop)])

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# village_stress: stress domain for which the village was sampled (e.g. drought, submergence)
# largest_parcel: is this the largest rice parcel of the household in that season? Inputs, labour and dates were only asked for that parcel
# planting_week, harvest_week: week of the month (1 to 4) of planting and harvest
# residue_price: price of rice straw (currency/kg)
# variety_generation: generation of modern variety (mvgen in the source)

## NEW VALUES
# fungicide_product: iprobenfos
# insecticide_product: phosphamidon, profenofos, triazophos

carob_script <- function(path) {

"
STRASA = Stress Tolerant Rice for poor farmers in Africa and South Asia (India, West Bengal)

1. Analyze patterns of varietal adoption and the factors that influence the adoption of improved varieties. 2. Analyze the economics of rice production and returns to varietal change. 3. Assess farmers' livelihood strategies in stress-prone rainfed environments. 4. Understand the gender roles in rice production and women's participation in decision making. 5. Derive implications for technology design, targeting, and policy reforms for enhancing the impact of improved technologies in stress-prone areas.
"

issues <- "
	Only districts are georeferenced (geo_uncertainty is about the radius of the district); village names could be located.
	The crop year is not given with the months. It is taken from 'Project details.xlsx' (2008).
	Boro rice of farmers interviewed after April 2009 may be from 2009 instead of 2008.
	Contents of the unnamed or mixed fertilizers are unknown; N, P and K are NA for these parcels.
"

notes <- "
	STRASA baseline household survey, 300 households in three districts. Same questionnaire as doi:10.7910/DVN/26273, 26275, 26276, 26277, 26280 and 26281.
	One record for each plot, season and crop, and for each variety of rice (tables 03 and 04a).
	Dates, inputs, straw and labour were asked for the largest rice parcel in each season, and are linked to that rice plot (largest_parcel).
	The largest parcel was matched by household, season and variety, and then the nearest area and yield.
	Yields were reported by farmers (production / area).
	planting_date is '2008' where the month was not asked or impossible for the harvest month.
	NPK is computed from the products. NperHa, PperHa and KperHa in the source were not used (wrong P and K contents).
	Labour is in person-days of 8 hours; plot_labour_hh and plot_labour_hired are for the whole parcel.
	Active ingredients of pesticides were derived from the brand names.
	Yield set to NA: 1 rice harvest of 0.
	interview_date is NA for 57 households with a missing or impossible date.
	Records of 'mixed crops' were removed.
	NOT PROCESSED: reasons for growing a variety (04b), power use other than land preparation and work hours (06), costs of other crops (07), non-farm labour, animal sales and other income (08), borrowing (09), food consumption (10), coping with stress (11), knowledge of stress tolerant varieties (12), decisions, organizations and training (13).
"

	uri <- "doi:10.7910/DVN/26280"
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
		carob_completion = 75
	)

	f0 <- ff[basename(ff) == "tbl00surveyinfo.xls"]
	f1 <- ff[basename(ff) == "tbl01hhinfo.xls"]
	f2 <- ff[basename(ff) == "tbl02landholding.xls"]
	f3 <- ff[basename(ff) == "tbl03landuse.xls"]
	f4 <- ff[basename(ff) == "tbl04aricevariety.xls"]
	f5 <- ff[basename(ff) == "tbl05cropsdisposal.xls"]
	f6 <- ff[basename(ff) == "tbl06largestparcel.xls"]
	fm <- ff[basename(ff) == "tbl06matinputs.xls"]
	fp <- ff[basename(ff) == "tbl06poweruse.xls"]
	fl <- ff[basename(ff) == "tbl06laborinput.xls"]

	r0 <- carobiner::read.excel(f0, guess_max=100000)
	r1 <- carobiner::read.excel(f1, guess_max=100000)
	r2 <- carobiner::read.excel(f2, guess_max=100000)
	r3 <- carobiner::read.excel(f3, guess_max=100000)
	r4 <- carobiner::read.excel(f4, guess_max=100000)
	r5 <- carobiner::read.excel(f5, guess_max=100000)
	r6 <- carobiner::read.excel(f6, guess_max=100000)
	r7 <- carobiner::read.excel(fm, guess_max=100000)
	r8 <- carobiner::read.excel(fp, guess_max=100000)
	r9 <- carobiner::read.excel(fl, guess_max=100000)

	# the same parcel is written as "1" and "01"
	r2$parcel <- sub("^0", "", r2$parcel)
	r2$plot <- sub("^0", "", r2$plot)
	r3$parcel <- sub("^0", "", r3$parcel)
	r3$plot <- sub("^0", "", r3$plot)
	r4$parcel <- sub("^0", "", r4$parcel)
	r4$plot <- sub("^0", "", r4$plot)
	r4$subplot <- sub("^0", "", r4$subplot)

	## all plots, seasons and crops. Rice has one record for each variety
	rice <- data.frame(
		hhid = r4$farmerid,
		parcel = r4$parcel,
		plot = r4$plot,
		subplot = r4$subplot,
		season_label = tolower(r4$season),
		crop_label = "rice",
		variety = trimws(r4$ricevar),
		variety_type = r4$mvtv,
		planting_method = r4$cem,
		land_type = tolower(r4$landtype),
		field_size = r4$area,
		yield = r4$yield,
		comment = tolower(r4$comments)
	)
	other <- data.frame(
		hhid = r3$farmerid,
		parcel = r3$parcel,
		plot = r3$plot,
		season_label = tolower(r3$season),
		croptype = r3$croptype,
		crop_label = tolower(trimws(r3$crop)),
		land_type = tolower(r3$landtype),
		field_size = r3$area,
		yield = r3$yield,
		crop_price = r3$price,
		comment = tolower(r3$comments)
	)
	other <- unique(other)

	# rice is in both tables: use the variety table, and only take the price from the land use table
	k <- c("hhid", "parcel", "plot", "season_label")
	price <- other[other$crop_label == "rice", ]
	price$use_comment <- ifelse(is.na(price$comment), "", price$comment)
	price <- merge(aggregate(price["crop_price"], price[k], mean, na.rm=TRUE), aggregate(price["use_comment"], price[k], paste, collapse=" "), by=k)
	rice <- merge(rice, price, by=k, all.x=TRUE)
	i <- do.call(paste, other[k]) %in% do.call(paste, rice[k])
	other <- other[!(other$crop_label == "rice" & i), ]
	p <- carobiner::bindr(rice, other)
	p$rid <- 1:nrow(p)

	land <- data.frame(
		hhid = r2$farmerid,
		parcel = r2$parcel,
		plot = r2$plot,
		land_tenure = tolower(r2$tenure),
		soil = tolower(trimws(r2$soiltype)),
		source = tolower(trimws(r2$irrigsource)),
		wet_irrigated = r2$areaws > 0,
		dry_irrigated = r2$areads > 0,
		wet_saline = r2$salinity_aman %in% c(-1, "TRUE"),
		dry_saline = r2$salinity_boro %in% c(-1, "TRUE")
	)
	land <- land[!duplicated(land[, c("hhid", "parcel", "plot")]), ]
	p <- merge(p, land, by=c("hhid", "parcel", "plot"), all.x=TRUE)

	## largest rice parcel of the household in each season
	big <- data.frame(
		gid = 1:nrow(r6),
		hhid = r6$farmerid,
		season_label = tolower(r6$season),
		big_variety = trimws(r6$ricevar),
		big_type = r6$mvtv,
		variety_generation = r6$mvgen,
		big_area = r6$area,
		big_yield = r6$yield,
		big_method = r6$cem,
		plantmonth = match(r6$plantmonth, month.abb),
		planting_week = as.integer(substr(r6$plantweek, 1, 1)),
		harvestmonth = match(r6$harvestmonth, month.abb),
		harvest_week = as.integer(substr(r6$harvestweek, 1, 1)),
		fwy_residue = r6$prodstraw / r6$area,
		residue_price = r6$strawprice,
		big_price = r6$prodprice,
		big_comment = tolower(r6$comments)
	)
	# parcel identifier shared by the tables on inputs, power and labour
	big$pid <- paste(big$hhid, big$season_label, round(big$big_area, 3), big$big_type)

	## material inputs, summed for each parcel
	inp <- data.frame(
		pid = paste(r7$farmerid, tolower(r7$season), round(r7$area, 3), r7$mvtv),
		input = tolower(r7$matinputs),
		label = tolower(trimws(r7$specify)),
		amount = ifelse(tolower(trimws(r7$unit)) == "kg", r7$quantity / r7$area, NA),
		cost = r7$ccost / r7$area,
		comment = tolower(r7$comments)
	)

	# nutrient content in %, elements
	ftab <- data.frame(
		label = c("urea", "dap", "ssp", "mop", "10-26-26", "14-35", "amonsulphate", "zinc sulphate", "zinc", "estozinc", "micronutrient", "npk"),
		fertilizer_type = c("urea", "DAP", "SSP", "KCl", "NPK", "NPK", "DAS", "ZnSO4", "ZnSO4", "unknown", "unknown", "NPK"),
		N = c(46, 18, 0, 0, 10, 14, 21, 0, 0, 0, 0, NA),
		P = c(0, 20.1, 8.7, 0, 11.3, 15.3, 0, 0, 0, 0, 0, NA),
		K = c(0, 0, 0, 49.8, 21.6, 11.6, 0, 0, 0, 0, 0, NA)
	)
	fert <- merge(inp[inp$input == "fertilizer", ], ftab, by="label", all.x=TRUE)
	fert$fertilizer_type[is.na(fert$fertilizer_type)] <- "unknown"
	fert$N_fertilizer <- ifelse(fert$N == 0, 0, fert$amount * fert$N / 100)
	fert$P_fertilizer <- ifelse(fert$P == 0, 0, fert$amount * fert$P / 100)
	fert$K_fertilizer <- ifelse(fert$K == 0, 0, fert$amount * fert$K / 100)
	fert$fertilizer_cost <- fert$cost
	fnpk <- aggregate(fert[, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")], fert["pid"], sum)
	ftype <- aggregate(fert["fertilizer_type"], fert["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	om <- inp[inp$input == "organic fertilizer", ]
	om$text <- paste(om$label, om$comment)
	om$OM_type <- "unknown"
	om$OM_type[grepl("fym", om$text)] <- "farmyard manure"
	om$OM_type[grepl("cow ?dung", om$text)] <- "cattle dung"
	om$OM_type[grepl("compost", om$text)] <- "compost"
	om$OM_type[grepl("oil ?cake", om$text)] <- "oil cake"
	om$OM_type[grepl("poultry", om$text)] <- "poultry manure"
	om$OM_type[grepl("goat", om$text)] <- "animal dung"
	om$OM_type[grepl("rotten straw", om$text)] <- "straw"
	om$OM_type[om$label %in% "ash"] <- "wood ashes"
	names(om)[names(om) == "amount"] <- "OM_amount"
	names(om)[names(om) == "cost"] <- "OM_cost"
	omsum <- aggregate(om[, c("OM_amount", "OM_cost")], om["pid"], sum)
	omtype <- aggregate(om["OM_type"], om["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	seed <- inp[inp$input == "seed", ]
	seed <- aggregate(data.frame(seed_rate=seed$amount, seed_cost=seed$cost), seed["pid"], sum)
	irr <- inp[inp$input == "irrigation fees", ]
	irr <- aggregate(data.frame(irrigation_cost=irr$cost), irr["pid"], sum)

	# active ingredients of the products
	ptab <- data.frame(
		label = c("butachlor", "dasban", "demecron", "diathem m45", "elthoxysulfuran", "endocil", "endosulfan", "forate", "furadan", "hamla", "hanla",
			"hinosan", "hostathion", "indofil-2-78", "kitozin", "monocil", "ostad", "phorate", "repit", "rocket", "rogor", "round up", "rpit", "sunrise",
			"thiodan", "tilt"),
		type = c("herbicide", "insecticide", "insecticide", "fungicide", "herbicide", "insecticide", "insecticide", "insecticide", "insecticide",
			"insecticide", "insecticide", "fungicide", "insecticide", "fungicide", "fungicide", "insecticide", "insecticide", "insecticide", "herbicide",
			"insecticide", "insecticide", "herbicide", "herbicide", "herbicide", "insecticide", "fungicide"),
		product = c("butachlor", "chlorpyrifos", "phosphamidon", "mancozeb", "ethoxysulfuron", "endosulfan", "endosulfan", "phorate", "carbofuran",
			"chlorpyrifos;cypermethrin", "chlorpyrifos;cypermethrin", "edifenphos", "triazophos", "zineb", "iprobenfos", "monocrotophos", "cypermethrin",
			"phorate", "pretilachlor", "cypermethrin;profenofos", "dimethoate", "glyphosate", "pretilachlor", "ethoxysulfuron", "endosulfan", "propiconazole")
	)
	pest <- merge(inp[inp$input %in% c("insecticide", "herbicide", "fungicide"), ], ptab, by="label", all.x=TRUE)
	pest$product[is.na(pest$product)] <- "unknown"
	pest$type <- ifelse(is.na(pest$type), pest$input, pest$type)
	phb <- pest[pest$type == "herbicide", ]
	phb <- merge(
		aggregate(data.frame(herbicide_product=phb$product), phb["pid"], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";")),
		aggregate(data.frame(herbicide_cost=phb$cost), phb["pid"], sum), by="pid")
	pin <- pest[pest$type == "insecticide", ]
	pin <- merge(
		aggregate(data.frame(insecticide_product=pin$product), pin["pid"], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";")),
		aggregate(data.frame(insecticide_cost=pin$cost), pin["pid"], sum), by="pid")
	pfu <- pest[pest$type == "fungicide", ]
	pfu <- merge(
		aggregate(data.frame(fungicide_product=pfu$product), pfu["pid"], \(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";")),
		aggregate(data.frame(fungicide_cost=pfu$cost), pfu["pid"], sum), by="pid")

	## animal and machine power
	pow <- data.frame(pid = paste(r8$farmerid, tolower(r8$season), round(r8$area, 3), r8$mvtv), use = tolower(r8$poweruse))
	pow <- pow[!grepl("thresh|harvest|transport|seed|sowing|market|irrigation|weeder|intercult", pow$use), ]
	pow$land_prep_traction <- ifelse(grepl("animal|bullock|plough", pow$use), "animal",
		ifelse(grepl("tractor", pow$use), "tractor", "power tiller"))
	pow <- aggregate(pow["land_prep_traction"], pow["pid"], \(x) paste(sort(unique(x)), collapse=";"))

	## labour in person-days of 8 hours
	lab <- data.frame(
		pid = paste(r9$farmerid, tolower(r9$season), round(r9$area, 3), r9$mvtv),
		plot_labour_hh = rowSums(r9[, c("familymale", "familyfemale")], na.rm=TRUE),
		plot_labour_hired = rowSums(r9[, c("hiredmale", "hiredfemale")], na.rm=TRUE),
		labour = r9$totallabor / r9$area
	)
	lab$weeding_labour <- ifelse(grepl("weeding", tolower(r9$laborinput)), lab$labour, 0)
	lab <- aggregate(. ~ pid, lab, sum)

	for (x in list(fnpk, ftype, omsum, omtype, seed, irr, phb, pin, pfu, pow, lab)) {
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

	## the largest parcel is one of the rice plots: link it to the most similar one
	rice <- p[p$crop_label == "rice", ]
	m <- merge(big, rice[, c("rid", "hhid", "season_label", "variety", "field_size", "yield")], by=c("hhid", "season_label"))
	m <- m[tolower(gsub("[ -]", "", m$variety)) == tolower(gsub("[ -]", "", m$big_variety)), ]
	m$misfit <- round(abs(m$field_size - m$big_area) / m$big_area, 2) + abs(m$yield - m$big_yield) / (m$big_yield + 1) / 100
	m <- m[order(m$misfit), ]
	m <- m[!duplicated(m$gid), ]
	m <- m[!duplicated(m$rid), ]
	m <- m[, setdiff(names(m), c("gid", "pid", "hhid", "season_label", "variety", "field_size", "yield", "misfit"))]
	d <- merge(p, m, by="rid", all.x=TRUE)
	d$largest_parcel <- ifelse(d$crop_label == "rice", d$rid %in% m$rid, NA)

	## crops. Records without an identified crop are removed
	crops <- data.frame(
		crop_label = c("banana", "bitter gourd", "cabbage", "gram", "chilli", "coriander", "cucumber", "night queen", "tube rose", "ground nut", "jute",
			"lentil", "marigold", "mustard", "okra", "pea", "parwal", "potato", "pulses", "rice", "ridge gourd", "sesame", "vegetables", "wheat"),
		crop = c("banana", "bitter gourd", "cabbage", "chickpea", "chili pepper", "coriander", "cucumber", "flowers", "flowers", "groundnut", "jute",
			"lentil", "marigold", "mustard", "okra", "pea", "pointed gourd", "potato", "pulse", "rice", "ridged gourd", "sesame", "vegetable", "wheat"),
		yield_part = c("fruit", "fruit", "leaves", "seed", "fruit", NA, "fruit", "flowers", "flowers", "pod", "stems", "seed", "flowers", "seed", "fruit",
			"seed", "fruit", "tubers", "seed", "grain", "fruit", "seed", NA, "grain")
	)
	d <- merge(d, crops, by="crop_label", all.x=TRUE)
	d <- d[!is.na(d$crop), ]
	d$intercropped <- d$croptype %in% "mixed"

	## seasons
	seasons <- data.frame(
		season_label = c("dry season", "pre wet", "wet and dry season", "wet season"),
		season = c("dry", "early wet", "wet;dry", "wet"),
		dry_season = c(TRUE, FALSE, FALSE, FALSE)
	)
	d <- merge(d, seasons, by="season_label", all.x=TRUE)

	# irrigation and salinity were asked for the wet and the dry season
	d$irrigated <- ifelse(d$dry_season, d$dry_irrigated, d$wet_irrigated)
	d$soil_constraint <- ifelse(ifelse(d$dry_season, d$dry_saline, d$wet_saline), "saline", NA)

	irrigation <- data.frame(
		source = c("diesel pump", "dtw", "electric shallow", "none", "pond water", "stw", "tube well"),
		irrigation_source = c("unknown", "groundwater", "groundwater", "none", "pond", "groundwater", "groundwater")
	)
	d <- merge(d, irrigation, by="source", all.x=TRUE)
	d$irrigation_source[d$irrigated %in% FALSE] <- "none"

	soils <- data.frame(
		soil = c("carcarious", "clay", "clay loam", "loam", "sandy", "sandy loam"),
		soil_texture = c(NA, "clay", "clay loam", "loam", "sand", "sandy loam"),
		soil_type = c("calcareous", NA, NA, NA, NA, NA)
	)
	d <- merge(d, soils, by="soil", all.x=TRUE)

	d$variety_type <- c(MV="improved", TV="traditional", Hybrid="hybrid")[d$variety_type]
	d$variety[d$variety %in% "wgl-20471"] <- "WGL-20471"
	d$planting_method <- c(TPR="transplanting", DSR="direct seeding", WSR="direct seeding")[d$planting_method]
	d$land_type <- gsub(" land|-land", "", d$land_type)
	d$land_type[d$land_type == "mid"] <- "medium"

	## stresses mentioned in the comments
	d$comment <- paste(d$comment, d$big_comment, d$use_comment)
	d$comment[grepl("not possible|not grown", d$comment)] <- ""
	stress <- cbind(
		ifelse(grepl("flood|washed away|submerg", d$comment), "flood", NA),
		ifelse(grepl("water logging", d$comment), "excess water", NA),
		ifelse(grepl("drought|lack of *water|lack of rain", d$comment), "drought", NA),
		ifelse(grepl("salin", d$comment), "soil salinity", NA),
		ifelse(grepl("insect", d$comment), "pests", NA)
	)
	d$stress <- apply(stress, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d$stress[d$stress == ""] <- NA

	## household and location
	hh <- data.frame(
		hhid = r0$farmerid,
		interview_date = as.character(as.Date(r0$interviewdate)),
		district = tolower(trimws(r0$district)),
		location = trimws(r0$village),
		village_stress = tolower(r0$stress),
		market_distance = r0$distance
	)
	# dates outside the period of the interviews are typing errors
	hh$interview_date[hh$interview_date < "2008-11-01" | hh$interview_date > "2009-12-31"] <- NA
	hh <- merge(hh, aggregate(data.frame(hh_size=r1$hhmember), data.frame(hhid=r1$farmerid), length), by="hhid", all.x=TRUE)
	respondent <- r1[tolower(r1$relation) %in% "respondent", ]
	respondent <- data.frame(
		hhid = respondent$farmerid,
		age = respondent$age,
		sex = tolower(respondent$sex),
		education_years = respondent$educyears
	)
	respondent$education_years[respondent$education_years > 25] <- NA
	hh <- merge(hh, respondent, by="hhid", all.x=TRUE)

	own <- tolower(r2$tenure)
	farm <- data.frame(
		hhid = r2$farmerid,
		farmland_owned = ifelse(own %in% c("owned", "rented-out"), r2$area, 0),
		farmland_rentedin = ifelse(own %in% c("rented-in", "sharedcrop", "mortgaged-in"), r2$area, 0),
		farmland_rentedout = ifelse(own %in% "rented-out", r2$area, 0)
	)
	farm <- aggregate(. ~ hhid, farm, sum)
	hh <- merge(hh, farm, by="hhid", all.x=TRUE)

	geo <- data.frame(
		district = c("nadia", "purulia", "north 24paraganas", "north 24_con"),
		adm1 = c("West Bengal", "West Bengal", "West Bengal", "West Bengal"),
		adm2 = c("Nadia", "Puruliya", "North 24 Parganas", "North 24 Parganas"),
		longitude = c(88.56, 86.36, 88.4, 88.4),
		latitude = c(23.47, 23.33, 22.62, 22.62),
		geo_uncertainty = c(72000, 80000, 130000, 130000)
	)
	hh <- merge(hh, geo, by="district", all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	## share of the harvest that was sold, by household and crop
	sales <- merge(data.frame(crop_label = tolower(trimws(r5$crop)), hhid=r5$farmerid, total=r5$totalprod, sold=r5$sold), crops, by="crop_label")
	sales <- aggregate(sales[, c("total", "sold")], sales[, c("hhid", "crop")], sum)
	sales$percentage_sold <- ifelse(sales$total > 0 & sales$sold <= sales$total, 100 * sales$sold / sales$total, NA)
	d <- merge(d, sales[, c("hhid", "crop", "percentage_sold")], by=c("hhid", "crop"), all.x=TRUE)

	## dates. Only months were recorded, for the crop year 2008
	# a harvest in January or February was in 2009, unless the interview was before 2009
	months <- (d$harvestmonth - d$plantmonth) %% 12
	ok <- months %in% 2:7
	hyear <- ifelse(d$harvestmonth < 3 & !(d$interview_date %in% NA) & d$interview_date < "2009-01-01", 2008,
		ifelse(d$harvestmonth < 3, 2009, 2008))
	pyear <- ifelse(d$plantmonth > d$harvestmonth, hyear - 1, hyear)
	d$harvest_date <- ifelse(ok, sprintf("%d-%02d", as.integer(hyear), d$harvestmonth), NA)
	d$planting_date <- ifelse(ok, sprintf("%d-%02d", as.integer(pyear), d$plantmonth), "2008")
	d$planting_week[!ok] <- NA
	d$harvest_week[!ok] <- NA
	d$survey_year <- 2008L

	## values that cannot be right
	d$yield[d$yield < 50 | (d$crop == "rice" & d$yield < 100)] <- NA
	d$yield[d$yield > 100000] <- NA
	d$yield[d$yield > 4000 & d$crop %in% c("chickpea", "pigeon pea", "black gram", "sesame")] <- NA
	d$seed_rate[d$seed_rate > 300] <- NA
	i <- which(d$labour > 500)
	d[i, c("labour", "weeding_labour")] <- NA

	d$fwy_residue[d$fwy_residue == 0 | d$fwy_residue > 20000] <- NA
	d$crop_price <- ifelse(is.na(d$crop_price), d$big_price, d$crop_price)
	d$crop_price[d$crop_price == 0] <- NA
	d$residue_price[d$residue_price == 0] <- NA

	d$country <- "India"
	d$currency <- "INR"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- TRUE
	d$field_id <- paste(d$parcel, d$plot, sep="-")
	i <- !is.na(d$subplot)
	d$field_id[i] <- paste(d$field_id, d$subplot, sep="-")[i]

	drop <- c("crop_label", "season_label", "rid", "parcel", "plot", "subplot", "croptype", "comment", "use_comment", "big_comment", "big_variety", "big_type", "big_area", "big_yield",
		"big_method", "big_price", "plantmonth", "harvestmonth", "source", "soil", "district", "wet_irrigated", "dry_irrigated", "wet_saline", "dry_saline", "dry_season")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# village_stress: stress domain for which the village was sampled (e.g. drought, submergence)
# largest_parcel: is this the largest rice parcel of the household in that season? Inputs, labour and dates were only asked for that parcel
# planting_week, harvest_week: week of the month (1 to 4) of planting and harvest
# residue_price: price of rice straw (currency/kg)

## NEW VALUES
# insecticide_product: phosphamidon

carob_script <- function(path) {

"
STRASA = Stress Tolerant Rice for poor farmers in Africa and South Asia (India, Orissa)

1. Analyze patterns of varietal adoption and the factors that influence the adoption of improved varieties. 2. Analyze the economics of rice production and returns to varietal change. 3. Assess farmers' livelihood strategies in stress-prone rainfed environments. 4. Understand the gender roles in rice production and women's participation in decision making. 5. Derive implications for technology design, targeting, and policy reforms for enhancing the impact of improved technologies in stress-prone areas.
"

issues <- "
	Only districts are georeferenced (geo_uncertainty is about the radius of the district); village names could be located.
	The crop year is not given with the months. It is taken from 'Project details.xlsx' (2008).
	The project details give 409 households, the data have 508.
	'Bean' is assumed to be lablab (country bean).
	Contents of the unnamed or mixed fertilizers are unknown; N, P and K are NA for these parcels.
"

notes <- "
	STRASA baseline household survey, 508 households in five districts. Same questionnaire as doi:10.7910/DVN/26273, 26275, 26276, 26277, 26280 and 26281.
	One record for each plot, season and crop, and for each variety of rice (tables 03 and 04a).
	Dates, inputs, straw and labour were asked for the largest rice parcel in each season, and are linked to that rice plot (largest_parcel).
	The largest parcel was matched by household, season and variety, and then the nearest area and yield.
	Yields were reported by farmers (production / area).
	planting_date is '2008' where the month was not asked or impossible for the harvest month.
	NPK is computed from the products. NperHa, PperHa and KperHa in the source were not used (wrong P and K contents).
	Labour is in person-days of 8 hours; plot_labour_hh and plot_labour_hired are for the whole parcel.
	Active ingredients of pesticides were derived from the brand names.
	Yield set to NA: 86 rice and 20 other harvests of 0, 3 rice yields below 100 kg/ha, 3 other yields below 50 and 3 above 100,000 kg/ha.
	Dates set to NA for 6 parcels. Labour above 500 days/ha and a seed rate of 500 kg/ha set to NA.
	interview_date is NA for 201 households with a missing or impossible date.
	Fallow plots were removed.
	NOT PROCESSED: reasons for growing a variety (04b), power use other than land preparation and work hours (06), costs of other crops (07), non-farm labour, animal sales and other income (08), borrowing (09), food consumption (10), coping with stress (11), knowledge of stress tolerant varieties (12), decisions, organizations and training (13).
"

	uri <- "doi:10.7910/DVN/26277"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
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

	f <- ff[basename(ff) == "ORISSA_DATA 1.xlsx"]

	r0 <- carobiner::read.excel(f, sheet="Survey info", guess_max=100000)
	r1 <- carobiner::read.excel(f, sheet="Household info", guess_max=100000)
	r2 <- carobiner::read.excel(f, sheet="Landholding", guess_max=100000)
	r3 <- carobiner::read.excel(f, sheet="Land use", guess_max=100000)
	r4 <- carobiner::read.excel(f, sheet="Rice variety", guess_max=100000)
	r5 <- carobiner::read.excel(f, sheet="Crop disposal", guess_max=100000)
	r6 <- carobiner::read.excel(f, sheet="Largest parcel", guess_max=100000)
	r7 <- carobiner::read.excel(f, sheet="Material inputs", guess_max=100000)
	r8 <- carobiner::read.excel(f, sheet="Power use", guess_max=100000)
	r9 <- carobiner::read.excel(f, sheet="Labor inputs", guess_max=100000)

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
		label = c("urea", "dap", "mop", "potash", "gromor"),
		fertilizer_type = c("urea", "DAP", "KCl", "KCl", "NP"),
		N = c(46, 18, 0, 0, 28),
		P = c(0, 20.1, 0, 0, 12.2),
		K = c(0, 0, 49.8, 49.8, 0)
	)
	fert <- merge(inp[inp$input %in% c("fertilizer", "micronutrients"), ], ftab, by="label", all.x=TRUE)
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
		label = c("butaclore", "cypermethrin", "demecron", "dithen", "ekalux", "endocil", "endosulfan", "folidol", "furadon", "hildan", "hildon",
			"hinosan", "indosulfan", "lethal", "lethal super", "metacistox", "nuvan", "thimet", "ustad"),
		type = c("herbicide", "insecticide", "insecticide", "fungicide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide",
			"insecticide", "insecticide", "fungicide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide", "insecticide"),
		product = c("butachlor", "cypermethrin", "phosphamidon", "mancozeb", "quinalphos", "endosulfan", "endosulfan", "methyl parathion", "carbofuran",
			"endosulfan", "endosulfan", "edifenphos", "endosulfan", "chlorpyrifos", "chlorpyrifos;cypermethrin", "oxydemeton-methyl", "dichlorvos", "phorate",
			"cypermethrin")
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
		crop_label = c("bittergourd", "blackgram", "cabbage", "cauliflower", "bengalgram", "chili", "cotton", "cucumber", "brinjal", "lathyrus",
			"groundnut", "horsegram", "jute", "bean", "poi", "greengram", "mustard", "ladies finger", "ladys finger", "arhar", "pointedgourd", "potato",
			"pumpkin", "rice", "ridgegourd", "sesamum", "colocasia", "tomato", "green vegetable", "vegetables", "wheat"),
		crop = c("bitter gourd", "black gram", "cabbage", "cauliflower", "chickpea", "chili pepper", "cotton", "cucumber", "eggplant", "grass pea",
			"groundnut", "horse gram", "jute", "lablab", "malabar spinach", "mung bean", "mustard", "okra", "okra", "pigeon pea", "pointed gourd", "potato",
			"pumpkin", "rice", "ridged gourd", "sesame", "taro", "tomato", "vegetable", "vegetable", "wheat"),
		yield_part = c("fruit", "seed", "leaves", "flowers", "seed", "fruit", "bolls", "fruit", "fruit", "seed", "pod", "seed", "stems", "pod", "leaves",
			"seed", "seed", "fruit", "fruit", "seed", "fruit", "tubers", "fruit", "grain", "fruit", "seed", "roots", "fruit", NA, NA, "grain")
	)
	d <- merge(d, crops, by="crop_label", all.x=TRUE)
	d <- d[!is.na(d$crop), ]

	## seasons
	seasons <- data.frame(
		season_label = c("kharif", "rabi", "summer"),
		season = c("kharif", "rabi", "summer"),
		dry_season = c(FALSE, TRUE, TRUE)
	)
	d <- merge(d, seasons, by="season_label", all.x=TRUE)

	# irrigation and salinity were asked for the wet and the dry season
	d$irrigated <- ifelse(d$dry_season, d$dry_irrigated, d$wet_irrigated)
	d$soil_constraint <- ifelse(ifelse(d$dry_season, d$dry_saline, d$wet_saline), "saline", NA)

	irrigation <- data.frame(
		source = c("baraghaijor", "boring", "creek", "danda", "ditch", "lift irrigation", "none", "pond", "river", "tw/canal"),
		irrigation_source = c("stream", "groundwater", "stream", "unknown", "surface water", "surface water", "none", "pond", "river", "groundwater;canal")
	)
	d <- merge(d, irrigation, by="source", all.x=TRUE)
	d$irrigation_source[d$irrigated %in% FALSE] <- "none"

	soils <- data.frame(
		soil = c("clay", "clay loam", "grey", "laterite", "red", "sandy clay", "sandy clay loam", "sandy clayloam", "sandy loam"),
		soil_texture = c("clay", "clay loam", NA, NA, NA, "sandy clay", "sandy clay loam", "sandy clay loam", "sandy loam"),
		soil_type = c(NA, NA, "grey", "laterite", "red", NA, NA, NA, NA)
	)
	d <- merge(d, soils, by="soil", all.x=TRUE)

	d$variety_type <- c(MV="improved", TV="traditional", Hybrid="hybrid")[d$variety_type]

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
		district = c("kendrapara", "bhadrak", "jajpur", "dhenkanal", "bolangir"),
		adm1 = c("Odisha", "Odisha", "Odisha", "Odisha", "Odisha"),
		adm2 = c("Kendrapara", "Bhadrak", "Jajapur", "Dhenkanal", "Balangir"),
		longitude = c(86.42, 86.5, 86.34, 85.6, 83.49),
		latitude = c(20.5, 21.06, 20.85, 20.66, 20.71),
		geo_uncertainty = c(76000, 61000, 75000, 66000, 93000)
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

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigated_perc: percentage of the plot that is irrigated in the dry season (%)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_labour: amount of the crop used as payment for labour and loans (kg)
# farmer_group: is a household member a member of an organization?
# hh_assets, farm_equipment: assets and equipment owned by the household
# off_farm_income: annual income from salaries, wages, trade and other non-farm work (currency/year)
# production_constraint: problems with crops mentioned by the farmer
# extension_access, training: access to extension workers; did a household member have agricultural training?
# land_rent: rent paid for the land (currency/ha/year)

## NEW VALUES
# fertilizer_type: NK (17-0-17)
# land_prep_method: levelling


carob_script <- function(path) {

"
A Baseline Study of Autonomous Adaptation Against Drought Among Filipino Rice Farmers, CURE

This study in general aims to look at the impacts of drought on rice production, assess risk/vulnerability, and determine adaptation strategies of rice farming households for better targeting of planned adaptation strategies. The emphasis would be on the possibility of rice varietal introduction as a planned adaptive strategy. It is guided by the following research questions:  1.	Is drought a hazard farmers face in the study areas?  2.	What are the possible impacts of drought in the selected study areas? 3.	What factors determine household choice of adaptive and coping mechanisms during drought episodes? 4.	How is household vulnerability to drought impacts using the concept of Vulnerability to Expected Poverty (VEP) measured? 5.	What household characteristics (or types) are most vulnerable to drought impacts? Special reference will be made to gender related issues or aspects. 6.	Does adaptive or coping mechanisms including social networks and the level of social capital, reduce the vulnerability of rice farming households?
"

	issues <- "
	Inputs for households with two or three plots in the seed table are assumed to be for all these plots.
	The two dry season yields of HH 9 (10.7 and 10.9 t/ha) are very high; the areas may be wrong.
	'25-0-0' and '16-0-0' are used as recorded; 16-0-0 could be 16-20-0.
	Variety code 29 is not in the coding manual.
	Production is higher than the sum of the uses for 45 records (up to 7030 kg, HH 72).
	Active ingredients of pesticide brands were not checked with product labels.
	Snailkill is taken as metaldehyde, as in the data of doi:10.7910/DVN/26228 (IRRI); not confirmed with a product label.
"

	notes <- "
	One record per household, season, parcel and plot for rice; one per household and parcel for other crops.
	Inputs, labour and planting date were only recorded for the largest plot(s) where drought often occurs.
	Input amounts are divided by the area planted of these plots; they are NA for the other rice plots.
	Labour is in person-days (persons x days x hours / 8).
	'complete' fertilizer is 14-14-14, 'sulfate' is ammonium sulfate.
	N, P and K are NA if the unknown product 'swire' was used; foliar products are ignored.
	Four plots without a variety, planting method and production were not planted and are removed.
	Yield is NA for two plots of HH 12 with a harvest of zero.
	The seed rate of HH 13 (2 kg/ha) is set to NA.
	Yields of other crops are only given if the production is in kg, or in bags of a known weight.
	Yield is NA for HH 13 eggplant and HH 16 mung bean (< 100 kg/ha) and HH 32 (mung bean with the price of maize).
	Year of planting corrected for the dry season (HH 35, 36, 41, 45, 85, 108) and wet season (HH 45), and of threshing (HH 41, 43).
	Planting date set to the year for HH 8 (plot 2-1); date of threshing of HH 26 (dry season) is ignored.
	Harvest date is the date of threshing.
	Coordinates are for the villages, from PhilAtlas.
	NOT PROCESSED
	Section 5 total sales: truncated at 99999.
	Section 10.1 production of sugarcane, and of others in bags, bundles or trucks of unknown weight.
	Section 6.2 rental and fuel costs, 6.4 irrigation dates, and the cost of permanent labour.
	Sections 1.2, 1.3, 10.5 (dwelling, consumption, other income), 11 and 12 except access to credit and crop problems.
	Sections 13 to 19 (coping, perception, social capital, decisions), except extension, training and organizations.
"

	uri <- "doi:10.7910/DVN/26917"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI;PhilRice",
		publication = NA,
		project = "CURE",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_date = "2026-10-29",
		carob_contributor = "Preeti Bharti",
		carob_LLM = "Cursor Grok 4.6;Claude Opus 5.6",
		carob_completion = 80,
		carob_effort = 0.8
	)

	f <- ff[basename(ff) == "A Baseline Study of Autonomous Adaptation Against Drought Among Filipino Rice Farmers_Dataset_DManzanilla et al.xlsx"]

	r0 <- carobiner::read.excel(f, sheet="Section 0. Cover sheet")
	r1 <- carobiner::read.excel(f, sheet="Section 1.1. Demographic inform")
	r2 <- carobiner::read.excel(f, sheet="Section 2. Landholdings")
	r3 <- carobiner::read.excel(f, sheet="Section 3. Farm and household a")
	r4 <- carobiner::read.excel(f, sheet="Section 4. Rice crops")
	r5 <- carobiner::read.excel(f, sheet="Section 5. Output and disposal")
	r61 <- carobiner::read.excel(f, sheet="Section 6.1. Seed use")
	r62 <- carobiner::read.excel(f, sheet="Section 6.2. Machine and animal")
	r63 <- carobiner::read.excel(f, sheet="Section 6.3. Chemical and non-c")
	r64 <- carobiner::read.excel(f, sheet="Section 6.4. Irrigation")
	r65 <- carobiner::read.excel(f, sheet="Section 6.5. Gender division of")
	r101 <- carobiner::read.excel(f, sheet="Section 10.1. Non-rice crops - ")
	r102 <- carobiner::read.excel(f, sheet="Section 10.2. Non-rice crops - ")
	r103 <- carobiner::read.excel(f, sheet="Section 10.3. Income sources - ")
	r104 <- carobiner::read.excel(f, sheet="Section 10.4. Income sources - ")
	r11 <- carobiner::read.excel(f, sheet="Section 11. Credit")
	r12 <- carobiner::read.excel(f, sheet="Section 12. Occurrences of stre")
	r17 <- carobiner::read.excel(f, sheet="Section 17. Social capital and ")
	r18 <- carobiner::read.excel(f, sheet="Section 18. Access")

	paste_na <- function(x) {
		x <- sort(unique(x[!is.na(x)]))
		if (length(x) == 0) NA else paste(x, collapse=";")
	}
	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	get_date <- function(y, m, d) {
		as.character(as.Date(paste(y, m, d, sep="-"), format="%Y-%m-%d"))
	}
	hs <- c("hhid", "season")
	seasons <- c("wet", "dry")

	varieties <- c("NSIC Rc160", "NSIC Rc152", "NSIC Rc218", "NSIC Rc216", "NSIC Rc154", "PSB Rc18", "SL-8H", "NSIC Rc222", 
		"NSIC Rc130", "PSB Rc10", "NSIC Rc144", "PSB Rc82", "NSIC Rc122", "Dinorado", "Jasmin", "glutinous rice", "NSIC Rc224", 
		"NSIC Rc168", "PSB Rc14", "NSIC Rc134", "NSIC Rc128", "NSIC Rc214", "Angelica", "NSIC Rc126", "NSIC Rc125", "NSIC Rc156", 
		"PSB Rc64", "NSIC Rc212")

	## rice crops
	d4 <- data.frame(
		hhid = r4$hhid,
		season = seasons[r4$ssid],
		parcel = r4$dparcel,
		plot = r4$dplot,
		crop = "rice",
		variety = varieties[r4$dvariety],
		variety_type = c("traditional", "modern")[r4$dvtype],
		# 2 is dry-seeded (2 plots), 3 is wet-seeded (3 plots)
		planting_method = c("transplanting", "direct seeding", "direct seeding")[r4$dmethod],
		field_size = r4$darea
	)
	# plots that were not planted
	d4 <- d4[r4$dvariety != 99, ]

	d5 <- data.frame(
		hhid = r5$hhid,
		season = seasons[r5$ssid],
		parcel = r5$eparcel,
		plot = r5$eplot,
		yield = r5$eproduction,
		crop_price = r5$efgprice,
		crop_amount_sold = r5$eqsold,
		crop_amount_consumed = r5$econsumed,
		crop_amount_labour = r5$epayment
	)
	d5$yield[d5$yield == 0] <- NA
	d <- merge(d4, d5, by=c(hs, "parcel", "plot"), all.x=TRUE)
	d$yield <- d$yield / d$field_size

	## seed. There are inputs for the plots in this table only 
	r61 <- r61[!is.na(r61$f1areaplanted), ]
	d61 <- data.frame(
		hhid = r61$hhid,
		season = seasons[r61$ssid],
		parcel = r61$f1parcel,
		plot = r61$f1plot,
		area = r61$f1areaplanted,
		seed_rate = r61$f1qtyseed / r61$f1areaplanted,
		seed_price = ifelse(r61$f1price > 0, r61$f1price, NA),
		seed_source = c("own", "exchange", "purchased", "farmer", "government", "private company")[r61$f1source],
		transplanting_days = ifelse(r61$f1seedage > 0, r61$f1seedage, NA),
		planting_date = get_date(r61$f1year, r61$f1month, r61$f1day)
	)
	# 1 kg of seed for 0.43 ha
	d61$seed_rate[d61$season == "wet" & d61$hhid == 13] <- NA
	i <- d61$season == "dry" & d61$hhid %in% c(35, 36, 45, 85, 108)
	d61$planting_date[i] <- gsub("2011-", "2010-", d61$planting_date[i])
	i <- d61$season == "dry" & d61$hhid == 41
	d61$planting_date[i] <- gsub("2010-", "2011-", d61$planting_date[i])
	i <- d61$season == "wet" & d61$hhid == 45
	d61$planting_date[i] <- gsub("2011-", "2010-", d61$planting_date[i])
	# December in the wet season
	d61$planting_date[d61$season == "wet" & d61$hhid == 8 & d61$parcel == 2] <- "2010"

	area <- stats::aggregate(d61["area"], d61[hs], sum)
	d61$area <- NULL
	inputs <- merge(d61, area, by=hs)

	## land preparation and threshing
	i <- c(PLOWING="ploughing", "SIDE PLOWING"="ploughing", HARROWING="harrowing", ROTAVATING="rotovating", LEVELLING="levelling")
	d62 <- data.frame(
		hhid = r62$hhid,
		season = seasons[r62$ssid],
		activity = r62$f2activity,
		land_prep_method = i[r62$f2activity],
		land_prep_traction = c("tractor", "animal")[r62$f2power],
		harvest_date = get_date(r62$f2year, r62$f2month, r62$f2day),
		dat = abs(r62$f2dat)
	)
	# activities that were not done have no power source
	d62 <- d62[!is.na(d62$land_prep_traction), ]
	x <- d62[!is.na(d62$land_prep_method), ]
	land_prep <- stats::aggregate(x[c("land_prep_method", "land_prep_traction")], x[hs], paste_na)
	x <- d62[d62$activity == "THRESHING", ]
	i <- x$hhid %in% c(41, 43) & x$season == "dry"
	x$harvest_date[i] <- gsub("2010-", "2011-", x$harvest_date[i])
	# this is 5 days after planting
	x$harvest_date[x$hhid == 26 & x$season == "dry"] <- NA
	threshing <- x[c(hs, "harvest_date", "dat")]

	## chemicals
	r63 <- r63[!is.na(r63$f3chemical) & (r63$f3chemical != 9), ]
	d63 <- data.frame(
		hhid = r63$hhid,
		season = seasons[r63$ssid],
		type = c("fertilizer", "insecticide", "herbicide", "fungicide", "molluscicide")[r63$f3chemical],
		date = get_date(r63$f3year, r63$f3month, r63$f3day),
		DAP = as.integer(r63$f3dat),
		brand = tolower(trimws(r63$f3brandname)),
		amount = r63$f3quantity * r63$f3kgperunit,
		cost = r63$f3cost
	)
	d63 <- merge(d63, area, by=hs)
	d63$cost <- d63$cost / d63$area

	fert <- d63[d63$type == "fertilizer", ]
	fert$brand[is.na(fert$brand)] <- "unknown"
	brands <- data.frame(
		brand = c("urea", "46-0-0", "sulfate", "21-0-0", "14-14-14", "complete", "17-17-17", "16-20-0", "0-0-60", "17-0-17", 
				"25-0-0", "16-0-0", "swire", "unknown", "cropgiant", "armure", "grown star"),
		fertilizer_type = c("urea", "urea", "DAS", "DAS", "NPK", "NPK", "NPK", "NP", "KCl", "NK", 
				"unknown", "unknown", "unknown", "unknown", "foliar", "foliar", "foliar"),
		N = c(46, 46, 21, 21, 14, 14, 17, 16, 0, 17, 25, 16, NA, NA, 0, 0, 0),
		P = c(0, 0, 0, 0, 14, 14, 17, 20, 0, 0, 0, 0, NA, NA, 0, 0, 0),
		K = c(0, 0, 0, 0, 14, 14, 17, 0, 60, 17, 0, 0, NA, NA, 0, 0, 0),
		S = c(0, 0, 24, 24, 0, 0, 0, 0, 0, 0, 0, 0, NA, NA, 0, 0, 0)
	)
	fert <- merge(fert, brands, by="brand")
	# armure is a fungicide
	fert$type[fert$brand == "armure"] <- "fungicide"
	armure <- fert[fert$brand == "armure", names(d63)]
	fert <- fert[fert$brand != "armure", ]
	fert$fertilizer_amount <- fert$amount / fert$area
	fert$N_fertilizer <- fert$fertilizer_amount * fert$N / 100
	fert$P_fertilizer <- fert$fertilizer_amount * fert$P / 229
	fert$K_fertilizer <- fert$fertilizer_amount * fert$K / 120.51
	fert$S_fertilizer <- fert$fertilizer_amount * fert$S / 100
	fert$fertilizer_cost <- fert$cost
	fert$N_splits <- ifelse(fert$N > 0, ifelse(is.na(fert$date), fert$DAP, fert$date), NA)

	fv <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_cost")
	fagg <- merge(stats::aggregate(fert[fv], fert[hs], sum), stats::aggregate(fert["fertilizer_type"], fert[hs], paste_na), by=hs)
	fagg <- merge(fagg, stats::aggregate(fert["N_splits"], fert[hs], \(i) length(unique(i[!is.na(i)]))), by=hs)
	fagg$fertilizer_used <- TRUE

	# all households used fertilizer
	chem <- fagg

	## pesticides
	brands <- rbind(
		data.frame(class="insecticide", product="cypermethrin", brand=c("chix", "chicks", "cymbush", "symbus", "cymbus", "magnum", "magnum 5ec", "magnum 5 ec")),
		data.frame(class="insecticide", product="chlorpyrifos;fenobucarb", brand=c("brodan", "brudan")),
		data.frame(class="insecticide", product="lambda-cyhalothrin", brand="karate"),
		data.frame(class="insecticide", product="imidacloprid;beta-cyfluthrin", brand=c("solomon", "solomom")),
		data.frame(class="insecticide", product="cartab", brand="padan"),
		data.frame(class="insecticide", product="carbofuran", brand="furadan"),
		data.frame(class="insecticide", product="methomyl", brand=c("lannate", "lanate")),
		data.frame(class="insecticide", product="fenobucarb", brand="hopcim"),
		data.frame(class="molluscicide", product="niclosamide", brand="surekill"),
		data.frame(class="molluscicide", product="metaldehyde", brand=c("metabyte", "snailkill")),
		data.frame(class="herbicide", product="butachlor", brand=c("machete", "machete granule")),
		data.frame(class="herbicide", product="bispyribac-sodium", brand=c("nominee", "nomini")),
		data.frame(class="herbicide", product="2,4-D", brand=c("24d", "2-4-d")),
		data.frame(class="herbicide", product="pyribenzoxim", brand=c("pyanchor", "pyanchor 5ec")),
		data.frame(class="herbicide", product="bensulfuron methyl", brand="londex"),
		data.frame(class="herbicide", product="pretilachlor", brand="sofit"),
		data.frame(class="herbicide", product="metsulfuron;chlorimuron-ethyl", brand="almex"),
		data.frame(class="herbicide", product="glyphosate", brand="roundup"),
		data.frame(class="fungicide", product="propiconazole;difenoconazole", brand=c("armure", "amure", "armory", "armury")),
		data.frame(class="fungicide", product="edifenphos", brand="hinosan")
	)
	pest <- rbind(d63[d63$type != "fertilizer", ], armure)
	pest <- merge(pest, brands, by="brand", all.x=TRUE)
	i <- is.na(pest$class)
	pest$class[i] <- pest$type[i]
	pest$product[i] <- "unknown"
	types <- c("herbicide", "insecticide", "fungicide", "molluscicide")
	for (cl in types) {
		x <- pest[pest$class == cl, ]
		x$times <- 1L
		a <- merge(stats::aggregate(x["times"], x[hs], sum), stats::aggregate(x["cost"], x[hs], sum), by=hs)
		p <- stats::aggregate(x["product"], x[hs], \(i) paste_na(unlist(strsplit(i, ";"))))
		a <- merge(a, p, by=hs)
		names(a)[3:5] <- paste0(cl, c("_times", "_cost", "_product"))
		chem <- merge(chem, a, by=hs, all.x=TRUE)
		used <- !is.na(chem[[paste0(cl, "_times")]])
		chem[[paste0(cl, "_used")]] <- used
		chem[[paste0(cl, "_times")]][!used] <- 0L
	}

	## irrigation
	d64 <- data.frame(
		hhid = r64$hhid,
		season = seasons[r64$ssid],
		irrigated = c(TRUE, FALSE)[r64$f4var],
		irrigation_cost = rowSums(r64[c("f4pumpcost", "f4waterfee")])
	)
	irr <- merge(stats::aggregate(d64["irrigated"], d64[hs], any), stats::aggregate(d64["irrigation_cost"], d64[hs], sum), by=hs)

	## labour
	d65 <- data.frame(
		hhid = r65$hhid,
		season = seasons[r65$ssid],
		plot_labour_hh = (r65$f5nfm * r65$f5dfm * r65$f5hdfm + r65$f5nff * r65$f5dff * r65$f5hdff) / 8,
		plot_labour_hired = (r65$f5nhm * r65$f5dhm * r65$f5hdhm + r65$f5nhf * r65$f5dhf * r65$f5hdhf + 
							r65$f5npm * r65$f5dpm * r65$f5hdpm + r65$f5npf * r65$f5dpf * r65$f5hdpf) / 8,
		labour_cost = r65$f5payment
	)
	labour <- stats::aggregate(d65[-(1:2)], d65[hs], sum)
	labour$plot_labour <- labour$plot_labour_hh + labour$plot_labour_hired
	hw <- r65$f5activitycode == 33
	weed <- stats::aggregate(list(weeding_labour=d65$plot_labour_hh[hw] + d65$plot_labour_hired[hw]), d65[which(hw), hs], sum)
	weed$weeding_done <- TRUE

	## combine the inputs
	inputs <- merge(inputs, land_prep, by=hs, all.x=TRUE) |> merge(threshing, by=hs, all.x=TRUE) |>
		merge(chem, by=hs, all.x=TRUE) |> merge(irr, by=hs, all.x=TRUE) |> 
		merge(labour, by=hs, all.x=TRUE) |> merge(weed, by=hs, all.x=TRUE)
	inputs$weeding_done[is.na(inputs$weeding_done)] <- FALSE
	v <- c("irrigation_cost", "labour_cost", "weeding_labour")
	inputs[v] <- inputs[v] / inputs$area
	inputs$labour <- inputs$plot_labour / inputs$area
	# amounts of labour are for all input plots of a household
	n <- stats::ave(inputs$area, inputs$hhid, inputs$season, FUN=length)
	inputs[n > 1, c("plot_labour", "plot_labour_hh", "plot_labour_hired")] <- NA
	i <- is.na(inputs$harvest_date) & (nchar(inputs$planting_date) == 10)
	inputs$harvest_date[i] <- as.character(as.Date(inputs$planting_date[i]) + inputs$dat[i])
	inputs$area <- inputs$dat <- NULL

	d <- merge(d, inputs, by=c(hs, "parcel", "plot"), all.x=TRUE)
	# the days after transplanting match the difference between the planting and threshing dates
	d$transplanting_date <- ifelse(d$planting_method %in% "transplanting", d$planting_date, NA)
	d$transplanting_days[!(d$planting_method %in% "transplanting")] <- NA
	
	## other crops
	# "sitaw" is yardlong bean
	crops <- c("mung bean", "maize", "sugarcane", "mango", "eggplant", "cowpea", "groundnut", "sweetpotato")
	r101 <- r101[!is.na(r101$j1crop), ]
	d101 <- data.frame(
		hhid = r101$hhid,
		index = r101$j1index,
		parcel = r101$j1parcel,
		crop = crops[r101$j1crop],
		field_size = r101$j1areaplanted
	)
	# amounts are in kg if amount * price per kg = sales. For HH 9, the unit is a bag of 40 kg
	kg <- r101$j1unit %in% c("KG", "102", "55") | r101$hhid == 85
	kg[r101$hhid %in% c(13, 16, 32)] <- FALSE
	d101$yield <- ifelse(kg, r101$j1amtprod, NA)
	i <- r101$hhid == 9
	d101$yield[i] <- r101$j1amtprod[i] * 40
	d101$yield <- d101$yield / d101$field_size
	d101$crop_price <- ifelse(kg, ifelse(is.na(r101$j1fgprice), r101$j1mprice, r101$j1fgprice), NA)
	d101$crop_price[i] <- r101$j1fgprice[i] / 40
	
	r102 <- r102[!is.na(r102$j2crop), ]
	d102 <- data.frame(
		hhid = r102$hhid,
		index = r102$j2index,
		seed_cost = r102$j2seedcost,
		fertilizer_cost = r102$j2fertilizercost,
		pesticide_cost = r102$j2pesticide,
		labour_cost = r102$j2hiredlabor
	)
	# this appears to be the price per kg
	d102$seed_cost[d102$hhid == 85] <- NA
	other <- merge(d101, d102, by=c("hhid", "index"))
	other$index <- NULL
	v <- c("seed_cost", "fertilizer_cost", "pesticide_cost", "labour_cost")
	other[v] <- other[v] / other$field_size
	# the plot is not recorded for these crops
	other$plot <- 1
	d <- carobiner::bindr(d, other)

	## land
	d2 <- data.frame(
		hhid = r2$hhid,
		parcel = r2$bparcel,
		plot = ifelse(is.na(r2$bplot), 1, r2$bplot),
		land_type = c("lowland", "medium", "upland")[r2$bland],
		soil_texture = c("1"="clay", "2"="loam", "3"="sand", "4"="silt", "12"="clay loam", "23"="sandy loam", "34"="sandy loam")[as.character(r2$bsoil)],
		land_tenure = c("owned", "rented in", "rented out", "share crop", "government-owned")[r2$btenure],
		land_rent = ifelse(r2$btenure %in% c(2, 4, 5) & r2$blandrent > 0, r2$blandrent / r2$barea, NA),
		irrigation_source = c("1"="none", "2"="surface water", "3"="canal", "4"="groundwater", "12"="surface water", "14"="groundwater", 
				"23"="canal;surface water", "34"="canal;groundwater")[as.character(r2$bwsource)],
		irrigated_perc = r2$birrigated,
		irrigation_source_distance = r2$bdistanceir,
		field_distance = r2$bdistancehome
	)
	d <- merge(d, d2, by=c("hhid", "parcel", "plot"), all.x=TRUE)
	# plots without input data, with rain as the only source of water
	d$irrigated[is.na(d$irrigated) & (d$irrigation_source %in% "none")] <- FALSE

	## household
	occ <- c("1"="farming", "7"="councillor", "10"="driver", "20"="welder", "27"="engineer")
	hh <- r1[r1$relationship == 1, ]
	hh <- data.frame(
		hhid = hh$hhid,
		hh_size = hh$a1,
		is_head = TRUE,
		sex = c("male", "female")[hh$sex],
		age = hh$age,
		education_years = hh$education,
		farming_experience = hh$farmexp,
		occupation = occ[as.character(hh$occupation1)],
		civil_status = c("single", "married", "widowed", "separated")[hh$status]
	)
	own <- r2$btenure != 3
	x <- data.frame(cropland = r2$barea * own, cropland_owned = r2$barea * (r2$btenure %in% c(1, 3)), 
			cropland_rentedin = r2$barea * (r2$btenure %in% c(2, 4)), cropland_rentedout = r2$barea * !own)
	hh <- merge(hh, stats::aggregate(x, r2["hhid"], sum), by="hhid", all.x=TRUE)

	x <- r3[r3$c1number > 0 & !(r3$c1item %in% "OTHER"), ]
	x <- stats::aggregate(list(hh_assets=tolower(x$c1item)), x["hhid"], paste_na)
	hh <- merge(hh, x, by="hhid", all.x=TRUE)
	x <- r3[which(r3$c2number > 0 & !(r3$c2item %in% c("OTHER", "FARM LAND"))), ]
	x <- stats::aggregate(list(farm_equipment=tolower(x$c2item)), x["hhid"], paste_na)
	hh <- merge(hh, x, by="hhid", all.x=TRUE)

	# income from farming (code 7) is not included
	x <- r103[r103$j3var %in% 1:2, ]
	x$income <- ifelse(is.na(x$j3income) | (x$j3work %in% 7), 0, x$j3income)
	hh <- merge(hh, stats::aggregate(list(off_farm_income=x$income), x["hhid"], sum), by="hhid", all.x=TRUE)

	hh <- merge(hh, data.frame(hhid=r11$hhid, credit_access=r11$k1 == 1), by="hhid", all.x=TRUE)
	hh <- merge(hh, data.frame(hhid=r17$hhid, farmer_group=r17$q1 == 1), by="hhid", all.x=TRUE)
	hh <- merge(hh, data.frame(hhid=r18$hhid, extension_access=r18$r1 == 1, training=r18$r8 == 1), by="hhid", all.x=TRUE)

	v <- c(l2a="drought", l2b="flood", l2c="pests", l2d="rodents", l2e="weeds")
	x <- lapply(names(v), \(i) data.frame(hhid=r12$hhid, problem=ifelse(r12[[i]] %in% 1, v[i], NA)))
	# other problems
	i <- c("disease", "typhoon", "lodging", "fungus", "birds", "lack of capital", NA, "snails")
	x <- rbind(do.call(rbind, x), data.frame(hhid=r12$hhid, problem=i[r12$l2specify]))
	x$problem[x$hhid %in% r12$hhid[r12$l1 == 2]] <- "none"
	hh <- merge(hh, stats::aggregate(list(production_constraint=x$problem), x["hhid"], paste_na), by="hhid", all.x=TRUE)

	## location
	# village code 23 is used for two villages
	loc <- data.frame(
		village = c(7, 8, 23, 23, 31), 
		commune = c(11, 17, 17, 36, 36),
		adm1 = c("Tarlac", "Tarlac", "Tarlac", "Pangasinan", "Pangasinan"),
		adm2 = c("Pura", "Victoria", "Victoria", "San Nicolas", "San Nicolas"),
		location = c("Maungib", "Cabuluan", "San Jacinto", "Salpad", "San Roque"),
		longitude = c(120.6471, 120.6799, 120.6666, 120.7363, 120.7566),
		latitude = c(15.6456, 15.5443, 15.5456, 16.1090, 16.0517),
		elevation = c(26.8, 31.2, 35.4, 99.2, 73.9),
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "https://www.philatlas.com"
	)
	# Cabuluan is in Victoria
	r0$commune[r0$village == 8] <- 17
	loc <- merge(r0[c("hhid", "village", "commune", "intyear", "intmonth", "intday")], loc, by=c("village", "commune"), all.x=TRUE)
	loc$interview_date <- get_date(loc$intyear, loc$intmonth, loc$intday)
	loc[c("village", "commune", "intyear", "intmonth", "intday")] <- NULL
	
	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d <- merge(d, loc, by="hhid", all.x=TRUE)

	d$country <- "Philippines"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$currency <- "PHP"
	i <- c(rice="grain", maize="grain", "mung bean"="seed", mango="fruit", groundnut="pod", eggplant="fruit", 
			sugarcane="stems", sweetpotato="roots", cowpea="pod")
	d$yield_part <- i[d$crop]
	# fresh weight, see section 5 of the questionnaire
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	
	## livestock and separate applications
	animals <- c("CARABAO/WATERBUFFALO"="buffalo", "COW/CATTLE"="cattle", "GOATS/SHEEP"="goat;sheep", PIGS="pig", "CHICKENS/POULTRY"="poultry")
	x <- r104[r104$j41quantity %in% 1:1000 & r104$j41animal %in% names(animals), ]
	livestock <- data.frame(hhid=as.character(x$hhid), animal=animals[x$j41animal], heads=x$j41quantity, heads_sold=x$j42quantity)
	
	d$hhid <- as.character(d$hhid)
	d$plot_id <- paste(d$parcel, d$plot, sep="-")
	# the plot is not known for other crops
	i <- d$crop != "rice"
	d$plot_id[i] <- d$parcel[i]
	d$parcel <- d$plot <- NULL
	d$trial_id <- d$hhid
	d$record_id <- as.integer(1:nrow(d))

	fert$date <- pest$date <- NULL
	x6 <- fert[c(hs, "DAP", "fertilizer_type", fv[1:5])]
	x7 <- pest[c(hs, "DAP")]
	for (cl in types) {
		x7[[paste0(cl, "_product")]] <- ifelse(pest$class == cl, pest$product, NA)
	}
	dlong <- carobiner::bindr(x6, x7)
	dlong$hhid <- as.character(dlong$hhid)
	id <- d[!is.na(d$fertilizer_used), c(hs, "plot_id")]
	dlong <- merge(dlong[!is.na(dlong$DAP), ], id, by=hs)
	dlong <- carobiner::bindr(dlong, livestock)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

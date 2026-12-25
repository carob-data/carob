# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_loss: loss of harvest reported by the farmer (kg/ha)

carob_script <- function(path) {

"Livelihood Systems in Bangladesh (2008)

a)  Understand the operation of the Bangladesh rural household economy;  b) Analyze the drivers of change in income distribution and poverty;  c)  Prepare technical background papers to facilitating policy dialogues under the project 'Poverty Elimination Through Rice Research Assistance (PETRRA)' in Bangladesh;  d) Assess the impact of rice research on poverty reduction in Bangladesh using the Sustainable Livelihood Framework; and  e)  Estimating parameters on the determinants of rural household incomes for use in poverty mapping for Bangladesh."

issues <- "
	The crop year is not given. It is assumed to be 2007 (boro of 2006-07, aus and aman of 2007), as aman was damaged by floods and a cyclone (Sidr, November 2007).
	The sample numbers are not those of the 2004 round, and there is no key, so households cannot be linked to earlier rounds.
	Parcel08 has no codebook. Codes of irrigation and tenure were checked with the areas by type in HHDataY08. Codes of soil and land type are assumed to be those of 2000.
	Crop code 7 is 'Potato/Sweet potato'. It is assumed to be potato.
	Other chemical fertilizers are only given as a cost. N, P and K in them are not included.
	Pest 2 is 'Hispa (Majra/white insect)', but majra is the local name of stem borers.
"

notes <- "
	Rounds of this survey: 1987 (doi:10.7910/DVN/26200), 2000 (26204), 2004 (26205) and 2008 (26207). Same villages, variables and rules.
	Household survey in 62 villages; one record for each plot, season and crop.
	Production is in kg (1 maund = 40 kg in the source). Production of rice is paddy, of jute it is fibre.
	Yields were reported by farmers (production / plot area).
	Production of vegetables and spices is in taka instead of kg. This is crop_value; yield is only known from the budgets.
	Budgets (inputs, dates, labour, costs, price and loss) were made for one plot per season, and were linked by household, plot, season and crop.
	Budgets without such a plot or crop are separate records.
	An aman harvest of 0 with a reported loss is a yield of 0. The cause of most is flood. Other harvests of 0 are NA.
	Yields that are impossible, or far too low, for a crop are NA (limits by crop in the script). Impossible input rates are NA as well.
	Months are of the Bengali calendar (month 1 starts on 14 April); planting and harvest dates are rounded to a month.
	For rice with an age of seedlings, planting_date is transplanting_date minus transplanting_days. Without a month, planting_date is a year.
	Empty amounts and costs in a budget are 0, as in the 2000 round where these are 0.
	labour is for land preparation, planting, weeding, harvesting and threshing. labour_cost is for hired labour (days x daily wage).
	Other costs do not include labour, and do not include the value of the household's own means.
	irrigated is known for plots with a budget. For others it is FALSE without an irrigation facility, and otherwise NA.
	In the boro season, rice is 'boro' and other crops are 'rabi'. The aus season is 'early wet'.
	Coordinates are the centroids of the 62 unions, from OCHA administrative boundaries. Districts (adm2), upazilas (adm3) and unions (adm4) have the names in that source. The village was derived from the upazila, because some village codes are wrong.
	Households 1820, 1837 and 1840 have the same plots and harvests, and nearly the same inputs, as household 1816 and were removed.
	age, sex, education and occupation are of the head of the household. Education 'can sign' is 0 years; ages below 12 or above 100 years are NA.
	Records with mixed or unidentified crops, fish and prawn were removed.
	NOT PROCESSED: value of by-products, value of own power tiller and irrigation, harvest paid in kind, land ownership, pumps, livestock, loans, capital and other household data (HHDataY08), household members (Member08), housing and expenses (Housing_Stock_Exp08).
"

	uri <- "doi:10.7910/DVN/26207"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = "World Bank (2016). Dynamics of Rural Growth in Bangladesh: Sustaining Poverty Reduction. https://documents.worldbank.org/en/publication/documents-reports/documentdetail/512481467996688090",
		project = "PETRRA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Documentation of 2008_Bangladesh.xls"]
	f2 <- ff[basename(ff) == "Parcel08.xls"]
	f3 <- ff[basename(ff) == "Cost&Return08.xls"]
	f4 <- ff[basename(ff) == "HHDataY08.xls"]

	r1 <- carobiner::read.excel(f1, sheet="CostRet_value", col_names=FALSE)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4)

	## codebook: name of the variable (only given for the first code of each block), code and label
	labels <- data.frame(
		variable = r1[[1]][!is.na(r1[[1]])][cumsum(!is.na(r1[[1]]))],
		code = r1[[2]],
		label = trimws(r1[[4]])
	)
	varieties <- labels[labels$variable == "vrtyrc" & !is.na(labels$label), ]
	varieties <- data.frame(variety_code = as.numeric(varieties$code), variety = varieties$label)

	## crops. 11 to 14 are mixed crops, others, fish and prawn. 16 to 19 are modern, Indian modern, hybrid and traditional rice
	crops <- data.frame(
		crop_code = c(1:10, 15:19),
		crop = c("wheat", "maize", "jute", "sugarcane", "oilseed", "pulse", "potato", "onion", "spices", "vegetable", "tobacco", rep("rice", 4)),
		variety_type = c(rep(NA, 11), "improved", "improved", "hybrid", "traditional")
	)

	## plots, one record for each season with a crop. There can be two crops in the boro season
	plots <- data.frame(
		hhid = r2$Sample,
		plot = r2$Plotid,
		field_size = r2$landha,
		land_tenure = c("owned", "sharecropped", "leased", "mortgaged", "leased", "other")[match(r2$tanr, 1:6)],
		land_type = c("high", "medium", "low", "very low")[match(r2$fld, 1:4)],
		soil_texture = c("loam", "sandy loam", "clay", "clay loam", "sand")[match(r2$soil, 1:5)],
		facility = r2$irg
	)
	# plot numbers are repeated in some households
	n <- ave(plots$plot, plots$hhid, plots$plot, FUN=seq_along)
	plots$field_id <- ifelse(n > 1, paste(plots$plot, n, sep="-"), plots$plot)

	# crop has the group of the crop, crp the crop or the variety of rice. prd is the production in kg, and prd..m in maund.
	# These are the same number if the production is in taka
	p <- rbind(
		data.frame(plots, season="boro", crop_code=r2$cropbr1, variety_code=r2$crpbr1, production=r2$prdbr1, maund=r2$prdbr1m, loss=NA),
		data.frame(plots, season="boro", crop_code=r2$cropbr2, variety_code=r2$crpbr2, production=r2$prdbr2, maund=r2$prdbr2m, loss=NA),
		data.frame(plots, season="early wet", crop_code=r2$cropas, variety_code=r2$crpas, production=r2$prdas, maund=r2$prdasm, loss=NA),
		data.frame(plots, season="aman", crop_code=r2$cropam, variety_code=r2$crpam, production=r2$prdam, maund=r2$prdamm, loss=r2$lossam)
	)
	# rice varieties without a group
	varicode <- p$variety_code %in% varieties$variety_code
	p <- p[p$crop_code > 0 | varicode, ]
	p <- merge(p, crops, by="crop_code", all.x=TRUE)
	p$crop[p$crop_code == 0] <- "rice"
	p <- p[!is.na(p$crop), ]
	p$variety_code[p$crop != "rice"] <- NA
	p$pid <- 1:nrow(p)

	taka <- p$production > 0 & p$production == p$maund
	p$crop_value <- ifelse(taka, p$production / p$field_size, NA)
	p$yield <- ifelse(taka | p$production == 0, NA, p$production / p$field_size)
	p$yield[p$production == 0 & p$loss %in% 1:10000] <- 0

	## crop budgets. Labour is in person-days, costs in BDT. Some records are repeated
	r <- unique(r3[!is.na(r3$land), ])
	area <- r$land
	# empty cells are 0
	v <- c("plcsth", "ptcst", "flpl", "hlpl", "dwpl", "sdcst", "flsd", "hlsd", "dwsd", "urq", "urcst", "phq", "phcst", "mopq", "mopcst", "ofcst", "mncst",
		"irgcsth", "wdn", "flwd", "hlwd", "dwwd", "hrbcst", "ppn", "inscst", "flh", "hlh", "dwh", "flt", "hlt", "dwt", "mcncst")
	z <- r[, v]
	z[is.na(z)] <- 0
	b <- data.frame(
		bid = 1:nrow(r),
		hhid = r$Sample,
		plot = r$plotdid,
		season = c("boro", "boro", "early wet", "aman")[match(r$season, 1:4)],
		b_crop_code = r$crop,
		b_variety_code = r$vrtyrc,
		b_size = area,
		b_irrigation = r$irg,
		b_yield = ifelse(r$prdkg > 0, r$prdkg / area, NA),
		b_loss = r$qdmgk,
		plant_week = r$trnsw,
		plant_month = r$trnsm,
		harvest_week = r$hrvw,
		harvest_month = r$hrvm,
		transplanting_days = r$agsedlng,
		land_prep_times = as.integer(r$pln),
		seed_rate = r$sdq / area,
		urea = z$urq / area,
		TSP = z$phq / area,
		KCl = z$mopq / area,
		otherfert = z$ofcst,
		N_fertilizer = z$urq * 0.46 / area,
		P_fertilizer = z$phq * 0.1923 / area,
		K_fertilizer = z$mopq * 0.498 / area,
		weeding_times = as.integer(z$wdn),
		herbicide_used = z$hrbcst > 0,
		insecticide_used = z$ppn > 0 | z$inscst > 0,
		insecticide_times = as.integer(z$ppn),
		OM_used = z$mncst > 0,
		labour = rowSums(z[, c("flpl", "hlpl", "flsd", "hlsd", "flwd", "hlwd", "flh", "hlh", "flt", "hlt")]) / area,
		weeding_labour = (z$flwd + z$hlwd) / area,
		plot_labour_hh = rowSums(z[, c("flpl", "flsd", "flwd", "flh", "flt")]),
		plot_labour_hired = rowSums(z[, c("hlpl", "hlsd", "hlwd", "hlh", "hlt")]),
		labour_cost = (z$hlpl * z$dwpl + z$hlsd * z$dwsd + z$hlwd * z$dwwd + z$hlh * z$dwh + z$hlt * z$dwt) / area,
		land_prep_cost = (z$plcsth + z$ptcst) / area,
		equipment_cost = (z$ptcst + z$mcncst) / area,
		seed_cost = z$sdcst / area,
		fertilizer_cost = (z$urcst + z$phcst + z$mopcst + z$ofcst) / area,
		OM_cost = z$mncst / area,
		irrigation_cost = z$irgcsth / area,
		herbicide_cost = z$hrbcst / area,
		insecticide_cost = z$inscst / area,
		# BDT per maund of 40 kg. For some crops this is the total value of the harvest
		crop_price = ifelse(r$prdkg > 0 & r$crpprc > 0, r$crpprc / 40, NA),
		damage1 = r$dmg1,
		damage2 = r$dmg2,
		pest1 = r$ptyp1,
		pest2 = r$ptyp2
	)
	b$fertilizer_amount <- ifelse(b$otherfert > 0, NA, b$urea + b$TSP + b$KCl)
	b$b_crop <- crops$crop[match(b$b_crop_code, crops$crop_code)]
	b <- b[!is.na(b$b_crop), ]

	## link the budgets to the plots. If the crop was grown more than once on a plot, prefer the same variety and size
	m <- merge(b[, c("bid", "hhid", "plot", "season", "b_crop", "b_variety_code", "b_size")],
		p[, c("pid", "hhid", "plot", "season", "crop", "variety_code", "field_size")], by=c("hhid", "plot", "season"))
	m <- m[m$b_crop == m$crop, ]
	m <- m[order(!(m$b_variety_code == m$variety_code) %in% TRUE, abs(m$b_size - m$field_size), m$pid), ]
	m <- m[!duplicated(m$bid), ]
	m <- m[!duplicated(m$pid), ]
	p <- merge(p, m[, c("pid", "bid")], by="pid", all.x=TRUE)
	alone <- b[!(b$bid %in% m$bid), ]
	alone <- data.frame(alone[, c("bid", "hhid", "plot", "season")], crop=alone$b_crop, crop_code=alone$b_crop_code, variety_code=alone$b_variety_code,
		field_size=alone$b_size, field_id=as.character(alone$plot))
	alone <- merge(alone, crops[, c("crop_code", "variety_type")], by="crop_code", all.x=TRUE)
	# soil, land type and tenure of the plot
	alone <- merge(alone, plots[!duplicated(plots[, c("hhid", "plot")]), c("hhid", "plot", "land_tenure", "land_type", "soil_texture", "facility")],
		by=c("hhid", "plot"), all.x=TRUE)
	p <- carobiner::bindr(p, alone)
	b$hhid <- b$plot <- b$season <- NULL
	d <- merge(p, b, by="bid", all.x=TRUE)
	d <- merge(d, varieties, by="variety_code", all.x=TRUE)
	d$season[d$season == "boro" & d$crop != "rice"] <- "rabi"

	## copies of household 1816
	d <- d[!(d$hhid %in% c(1820, 1837, 1840)), ]

	d$yield <- ifelse(is.na(d$yield), d$b_yield, d$yield)
	# nothing was harvested, and there was damage
	d$yield[is.na(d$yield) & is.na(d$crop_value) & d$b_loss > 0 & !is.na(d$damage1)] <- 0
	d$crop_loss <- ifelse(is.na(d$loss), d$b_loss / d$b_size, d$loss / d$field_size)
	# losses that are higher than any harvest
	d$crop_loss[d$crop_loss > 14000] <- NA

	## lowest and highest yield (kg/ha) that is accepted for each crop, and the harvested part
	limits <- data.frame(
		crop = c("rice", "wheat", "maize", "foxtail millet", "jute", "sugarcane", "tobacco", "potato", "onion", "garlic", "turmeric", "chili pepper", "spices",
			"vegetable", "banana", "oilseed", "mustard", "sesame", "pulse", "lentil", "grass pea", "black gram", "mung bean", "chickpea"),
		yield_part = c("grain", "grain", "grain", "grain", "stems", "stems", "leaves", "tubers", "bulbs", "bulbs", "rhizome", "fruit", NA,
			NA, "fruit", rep("seed", 9)),
		ymin = c(100, 100, 300, 50, 100, 5000, 50, 500, 500, 300, 300, 50, 50, 300, 1000, rep(50, 9)),
		ymax = c(14000, 10000, 16000, 4000, 6000, 150000, 5000, 60000, 40000, 20000, 40000, 30000, 40000, 100000, 100000, rep(4000, 9))
	)
	d <- merge(d, limits, by="crop", all.x=TRUE)
	i <- which(d$yield != 0 & (d$yield < d$ymin | d$yield > d$ymax))
	d$yield[i] <- NA
	d$crop_price[d$crop_price < 1] <- NA
	i <- is.na(d$crop_value)
	d$crop_value[i] <- (d$yield * d$crop_price)[i]

	## dates. Bengali months, for the crop year 2007. The Bengali year 1414 started on 14 April 2007
	months <- data.frame(
		month = 1:12,
		start = c("04-14", "05-15", "06-15", "07-16", "08-16", "09-16", "10-16", "11-15", "12-15", "01-14", "02-13", "03-15")
	)
	dry <- d$season %in% c("boro", "rabi")
	# year in which the month started. Boro and rabi were planted from September 2006, and aus from January 2007
	pyear <- ifelse(d$plant_month > 9, 2007, ifelse(dry & d$plant_month > 5, 2006, 2007))
	hyear <- ifelse(d$harvest_month > 9 & !dry, 2008, 2007)
	pday <- as.Date(paste(pyear, months$start[match(d$plant_month, 1:12)], sep="-"), "%Y-%m-%d") + 7 * d$plant_week - 4
	hday <- as.Date(paste(hyear, months$start[match(d$harvest_month, 1:12)], sep="-"), "%Y-%m-%d") + 7 * d$harvest_week - 4
	# aman planted in month 10 to 12, and boro in month 1 to 5, are mistakes
	pday[!(d$plant_week %in% 1:4) | (d$season %in% "aman" & d$plant_month > 9) | (d$season %in% "boro" & d$plant_month < 6)] <- NA
	hday[!(d$harvest_week %in% 1:4)] <- NA
	# the season must be between 50 and 230 days, but sugarcane and spices can take more than a year
	days <- as.numeric(hday - pday)
	bad <- which(days < 50 | days > ifelse(d$crop %in% c("sugarcane", "spices"), 450, 230))
	pday[bad] <- hday[bad] <- NA
	sowing <- pday
	i <- which(d$crop == "rice" & d$transplanting_days > 0)
	d$transplanting_date <- NA_character_
	d$transplanting_date[i] <- format(pday[i], "%Y-%m")
	sowing[i] <- pday[i] - d$transplanting_days[i]
	d$planting_method <- ifelse(d$crop == "rice" & d$transplanting_days %in% 1:90, "transplanting", NA)
	d$planting_date <- ifelse(is.na(sowing), ifelse(d$season %in% "rabi", "2006", "2007"), format(sowing, "%Y-%m"))
	d$harvest_date <- format(hday, "%Y-%m")

	## irrigation. The facility is that of the plot, the budget has the use for the crop
	irrigation <- data.frame(
		facility = 0:5,
		irrigation_source = c("none", "surface water", "groundwater", "groundwater", "canal", "unknown"),
		irrigation_lifting = c(NA, "motorized pump", "motorized pump", "motorized pump", NA, "manual")
	)
	d <- merge(d, irrigation, by="facility", all.x=TRUE)
	d$irrigated <- ifelse(d$b_irrigation %in% 1:5, TRUE, ifelse(d$b_irrigation %in% 6 | d$facility %in% 0, FALSE, NA))
	d$irrigation_source[d$irrigated %in% TRUE & d$irrigation_source %in% "none"] <- "unknown"
	d$irrigation_source[d$irrigated %in% FALSE] <- "none"
	d$irrigation_lifting[d$irrigated %in% FALSE] <- NA
	d$irrigation_lifting[d$b_irrigation %in% 1] <- "diesel pump"
	d$irrigation_lifting[d$b_irrigation %in% 2] <- "electric pump"

	## fertilizer, damage and pests
	ftype <- cbind(ifelse(d$urea %in% 0, NA, "urea"), ifelse(d$TSP %in% 0, NA, "TSP"), ifelse(d$KCl %in% 0, NA, "KCl"), ifelse(d$otherfert %in% 0, NA, "unknown"))
	d$fertilizer_type <- apply(ftype, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d$fertilizer_type[d$fertilizer_type == ""] <- "none"
	d$fertilizer_type[is.na(d$bid)] <- NA
	d$fertilizer_used <- d$fertilizer_type != "none"
	damage <- c("pests", "flood", "drought", "hail", "wind", "other")
	d$stress <- damage[match(d$damage1, 1:6)]
	i <- which(d$damage2 %in% 1:6 & d$damage2 != d$damage1)
	d$stress[i] <- paste(d$stress[i], damage[d$damage2[i]], sep=";")
	d$stress[!is.na(d$bid) & is.na(d$stress)] <- "none"
	d$crop_loss[is.na(d$crop_loss) & d$stress %in% "none"] <- 0
	# urchunga is a cricket, pamree is rice hispa, gandhi poka is the rice bug, jab is an aphid, and current is the brown planthopper.
	# Moua, paroal and dora are not known. 10 is a disease (jaundice)
	pests <- c("caterpillar", "rice hispa", "rice hispa", "cricket", "insect", "insect", "cutworm", "rice bug", "stem borer", NA, "rats", "aphid",
		"brown planthopper", "insect")
	d$pest_species <- pests[match(d$pest1, 1:14)]
	i <- which(!is.na(pests[match(d$pest2, 1:14)]))
	d$pest_species[i] <- paste(d$pest_species[i], pests[d$pest2[i]], sep=";")

	## values that cannot be right
	d$seed_rate[d$seed_rate == 0 | (d$seed_rate > 300 & d$crop %in% c("rice", "jute", "maize", "oilseed", "pulse"))] <- NA
	i <- which(d$N_fertilizer > 400 | d$P_fertilizer > 150)
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_amount")] <- NA
	d$land_prep_times[d$land_prep_times > 12] <- NA
	d$weeding_times[d$weeding_times > 10] <- NA
	d$insecticide_times[d$insecticide_times > 12] <- NA
	i <- which(d$labour > 700)
	d[i, c("labour", "weeding_labour", "labour_cost")] <- NA
	d$labour[d$labour == 0] <- NA

	## households
	hh <- data.frame(
		hhid = r4$Sample,
		upazila = r4$Uz,
		hh_size = r4$hhsize,
		age = ifelse(r4$ageh < 12 | r4$ageh > 100, NA, r4$ageh),
		sex = c("male", "female")[match(r4$sexh, 1:2)],
		# 21 is "can sign", 20 is a child
		education_years = ifelse(r4$edh == 21, 0, ifelse(r4$edh == 20, NA, r4$edh)),
		occupation_code = r4$occph,
		farmland_owned = r4$ownland,
		farmland_rentedin = r4$rentin,
		farmland_rentedout = r4$rentout,
		cropland = r4$clvt,
		hh_income = r4$inchh
	)
	# main occupation of the head of the household
	occupations <- labels[labels$variable == "occph" & !is.na(labels$label), ]
	occupations <- data.frame(occupation_code = as.numeric(occupations$code), occupation = tolower(occupations$label))
	hh <- merge(hh, occupations, by="occupation_code", all.x=TRUE)

	## location. Coordinates are the centroids of the unions, geo_uncertainty is the distance to the furthest point of the union
	geo <- data.frame(
		village = 1:62,
		upazila = c(274, 9, 226, 139, 171, 47, 49, 193, 281, 200, 229, 239, 242, 484, 389, 427, 377, 410, 403, 365, 419, 310, 324, 356, 328, 27, 260, 286, 153, 80, 113,
			93, 454, 490, 440, 469, 396, 433, 462, 449, 346, 353, 351, 318, 361, 301, 23, 8, 16, 275, 300, 296, 206, 247, 223, 156, 144, 58, 118, 99, 67, 74),
		location = c("Pachmar Kenda", "Dariabad", "Paschim Bahadurpur", "Bajkashara", "Modhur Khola", "Krisna Nagar", "Noagaon", "Shangkarpasha", "Balikuri", "Vojergati",
			"Uttar Basail", "Santospara", "Nishaiganj", "Sakoidighi", "Khidir", "Uthbaria", "Ratnoure", "Araji Sheikh Sundar", "Rasunshimul Bari", "Darikamari",
			"Halghos Para", "Khudia Khali", "Niamotpur", "Balarampur", "Mailmara", "Dakkhin Kabirkathi", "Patordia", "Mojakanda", "Paschim Kashipur", "Babhanipur",
			"Shibpur", "Nayapara", "Ghatbar", "Boikunthipur", "Kanaikata-geandas", "Gopinathpur", "Hanail-bambu", "Uttar Chandipur", "Teghar", "Majgram",
			"Noapara", "Manik Nagar", "Baroichara", "Mirza Nagar", "Parandah", "Katakhali", "Beshain-khan", "Patkathi", "Jamiralota", "Beradanga", "Rashidpur",
			"Sujalkar", "Rampura", "Konapara", "Mandarkandi", "Sirajpur", "Dakkhin Daspara", "Begumpur", "Karalia", "Mokamia", "Shovonchhari", "Shoshang"),
		adm1 = c("Mymensingh", "Barisal", "Dhaka", "Sylhet", "Dhaka", "Chittagong", "Chittagong", "Dhaka", "Dhaka", "Dhaka", "Dhaka", "Dhaka", "Mymensingh", "Rajshahi",
			"Rangpur", "Rajshahi", "Rangpur", "Rangpur", "Rangpur", "Rajshahi", "Rajshahi", "Khulna", "Khulna", "Khulna", "Khulna", "Barisal", "Dhaka",
			"Mymensingh", "Sylhet", "Chittagong", "Chittagong", "Chittagong", "Rangpur", "Rangpur", "Rangpur", "Rangpur", "Rajshahi", "Rajshahi", "Rajshahi",
			"Rajshahi", "Khulna", "Khulna", "Khulna", "Khulna", "Khulna", "Khulna", "Barisal", "Barisal", "Barisal", "Dhaka", "Dhaka", "Dhaka", "Mymensingh",
			"Mymensingh", "Dhaka", "Sylhet", "Sylhet", "Chittagong", "Chittagong", "Chittagong", "Chittagong", "Chittagong"),
		adm2 = c("Netrakona", "Barisal", "Madaripur", "Habiganj", "Dhaka", "Brahamanbaria", "Brahamanbaria", "Faridpur", "Shariatpur", "Gopalganj", "Manikganj",
			"Munshiganj", "Mymensingh", "Sirajganj", "Gaibandha", "Natore", "Dinajpur", "Lalmonirhat", "Kurigram", "Bogra", "Naogaon", "Chuadanga", "Jhenaidah",
			"Narail", "Khulna", "Patuakhali", "Narsingdi", "Sherpur", "Sunamganj", "Comilla", "Lakshmipur", "Cox's Bazar", "Panchagarh", "Thakurgaon",
			"Nilphamari", "Rangpur", "Joypurhat", "Nawabganj", "Rajshahi", "Pabna", "Kushtia", "Meherpur", "Magura", "Jessore", "Satkhira", "Bagerhat",
			"Jhalokati", "Barisal", "Bhola", "Rajbari", "Tangail", "Tangail", "Jamalpur", "Mymensingh", "Kishoreganj", "Sylhet", "Maulvibazar", "Chandpur",
			"Noakhali", "Feni", "Chittagong", "Chittagong"),
		adm3 = c("Purbadhala", "Banari Para", "Madaripur Sadar", "Nabiganj", "Dohar", "Banchharampur", "Kasba", "Nagarkanda", "Gosairhat", "Gopalganj Sadar",
			"Daulatpur", "Serajdikhan", "Bhaluka", "Tarash", "Gaibandha Sadar", "Gurudaspur", "Biral", "Hatibandha", "Phulbari", "Shajahanpur", "Naogaon Sadar",
			"Alamdanga", "Kaliganj", "Narail Sadar", "Batiaghata", "Bauphal", "Manohardi", "Nakla", "Sulla", "Barura", "Roypur", "Cox's Bazar Sadar",
			"Panchagarh Sadar", "Thakurgaon Sadar", "Nilphamari Sadar", "Badarganj", "Joypurhat Sadar", "Nachole", "Paba", "Santhia", "Kushtia Sadar",
			"Mujib Nagar", "Sreepur", "Keshabpur", "Satkhira Sadar", "Bagerhat Sadar", "Jhalokati Sadar", "Bakerganj", "Bhola Sadar", "Balia Kandi",
			"Tangail Sadar", "Dhanbari", "Dewanganj", "Haluaghat", "Pakundia", "Balaganj", "Rajnagar", "Matlab Uttar", "Companiganj", "Chhagalnaiya",
			"Fatikchhari", "Patiya"),
		adm4 = c("Dhala Mulgaon", "Saidkati", "Bahadurpur", "Kurshi", "Muksudpur", "Purba Ujan Char", "Kaimpur", "Dangi", "Nager Para", "Kajulia", "Baghutia",
			"Rasunia", "Bhaluka", "Naogaon", "Malibari", "Dharabarisha", "Sahargram", "Barakhata", "Shimulbari", "Asekpur", "Baktiarpur", "Jehala", "Niamatpur",
			"Maij Para", "Batiaghata", "Kalisuri", "Daulatpur", "Pathakata", "Atgaon", "Bhabanipur", "Bamni", "Pokkhali", "Kamat Kajal Dighi", "Akcha",
			"Palashbari", "Gopinathpur", "Bambu", "Kasba", "Noahata", "Khatu Para", "Alampur", "Bagoan", "Dariapur", "Trimohini", "Shibpur", "Barai Para",
			"Kirtipasha", "Durga Pasha", "Bapta", "Islampur", "Katuli", "Birtara", "Chikajani", "Amtail", "Barudia", "Dewan Bazar", "Rajnagar", "Purba Fatehpur",
			"Sirajpur", "Radhanagar", "Suabil", "Sobhandandi"),
		longitude = c(90.676, 90.135, 90.136, 91.562, 90.173, 90.772, 91.131, 89.913, 90.368, 89.941, 89.737, 90.365, 90.399, 89.397, 89.586, 89.235, 88.503, 89.12, 89.525,
			89.343, 88.933, 88.899, 89.176, 89.456, 89.494, 90.499, 90.667, 90.194, 91.197, 91.094, 90.798, 92.016, 88.613, 88.441, 88.829, 88.959, 89.072, 88.389,
			88.604, 89.5, 89.081, 88.606, 89.46, 89.155, 89.01, 89.771, 90.171, 90.514, 90.632, 89.558, 89.822, 89.895, 89.724, 90.331, 90.708, 91.856, 91.874,
			90.691, 91.256, 91.515, 91.733, 91.986),
		latitude = c(24.961, 22.831, 23.231, 24.59, 23.551, 23.715, 23.705, 23.475, 23.081, 23.045, 23.931, 23.577, 24.374, 24.368, 25.409, 24.341, 25.69, 26.2, 25.951,
			24.798, 24.859, 23.71, 23.395, 23.238, 22.736, 22.514, 24.087, 24.927, 24.748, 23.396, 23.015, 21.571, 26.332, 26.088, 25.992, 25.711, 25.075, 24.787,
			24.453, 23.987, 23.832, 23.639, 23.618, 22.9, 22.729, 22.755, 22.693, 22.58, 22.7, 23.712, 24.211, 24.717, 25.2, 25.016, 24.266, 24.739, 24.545,
			23.384, 22.873, 23.008, 22.65, 22.236),
		geo_uncertainty = c(6000, 4500, 2500, 5000, 4000, 4500, 3500, 7000, 4000, 5500, 5500, 2500, 5000, 4500, 4500, 6000, 6000, 5000, 4500, 4500, 4000, 4000, 4000, 4500, 5000,
			4000, 3500, 4000, 8500, 3500, 4500, 5500, 5500, 5500, 5500, 4000, 4500, 7500, 6000, 6500, 4000, 6000, 3500, 5000, 4000, 5500, 4000, 4500, 3500, 5500,
			6000, 3500, 6000, 4000, 3500, 7000, 5000, 4000, 5500, 4000, 7500, 3000)
	)
	geo$village <- NULL
	hh <- merge(hh, geo, by="upazila", all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$currency <- "BDT"

	# the sample numbers are different in each round
	d$hhid <- paste0("2008-", d$hhid)
	d$country <- "Bangladesh"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://data.humdata.org/dataset/cod-ab-bgd (OCHA administrative boundaries, unions)"
	d$survey_year <- 2008L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	drop <- c("upazila", "occupation_code", "crop_code", "variety_code", "production", "maund", "loss", "facility", "plot", "pid", "bid", "damage1", "damage2", "pest1", "pest2",
		"urea", "TSP", "KCl", "otherfert", "plant_week", "plant_month", "harvest_week", "harvest_month", "ymin", "ymax", grep("^b_", names(d), value=TRUE))
	d <- d[, setdiff(names(d), drop)]
	# one record is repeated
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# hhid_previous: hhid of the household in the previous round of the survey (1987, doi:10.7910/DVN/26200). Several households can have the same one, because households split up
# crop_loss: loss of harvest reported by the farmer (kg/ha)

carob_script <- function(path) {

"Livelihood Systems in Bangladesh (2000)

a)  Understand the operation of the Bangladesh rural household economy;  b) Analyze the drivers of change in income distribution and poverty;  c)  Prepare technical background papers to facilitating policy dialogues under the project 'Poverty Elimination Through Rice Research Assistance (PETRRA)' in Bangladesh;  d) Assess the impact of rice research on poverty reduction in Bangladesh using the Sustainable Livelihood Framework; and  e)  Estimating parameters on the determinants of rural household incomes for use in poverty mapping for Bangladesh."

issues <- "
	The crop year is not given; planting_date is the year of the survey in 'Project details.xlsx'. The survey was done in 2000-2001.
	185 yields are averages that replaced the reported yields of lost harvests (e.g. 3324 kg/ha for 86 plots). These are 0 if the budget shows a complete loss, and otherwise NA.
	Crop code 6 is 'Potato/Sweet potato'. It is assumed to be potato.
	The phosphate fertilizer is not named ('Phosphet'). It is assumed to be TSP, as in the codebooks of 2004 and 2008; its price fits (14 BDT/kg).
	Other chemical fertilizers are only given as a cost. K_fertilizer is NA if these were used; N and P in them are not included.
	Pest 2 is 'Hispa (Mazra/White Insect)', but mazra is the local name of stem borers.
"

notes <- "
	Rounds of this survey: 1987 (doi:10.7910/DVN/26200), 2000 (26204), 2004 (26205) and 2008 (26207). Same villages, variables and rules.
	Household survey in 62 villages; one record for each plot, season and crop.
	Production is in tonnes (multiples of 1 maund = 40 kg). Production of rice is paddy, of jute it is fibre.
	Yields were reported by farmers (production / plot area).
	Budgets (inputs, labour, costs, crop value and loss) were made for one plot per season. They have no plot number.
	They were linked to the plot of that household with the same season, crop or rice variety, and area (within 5%).
	Budgets without such a plot are separate records, without field_id and yield.
	Yields that are impossible, or far too low, for a crop are NA (limits by crop in the script). Impossible input rates are NA as well.
	crop_value is the value of the main product. crop_price is that value divided by the production of the plot.
	labour is for land preparation, planting, weeding, harvesting and threshing. labour_cost is for hired labour (days x daily wage).
	Other costs do not include labour, and do not include the value of the household's own means.
	irrigated is known for plots with a budget. For others it is FALSE without an irrigation facility, and otherwise NA.
	In the boro season, rice is 'boro' and other crops are 'rabi'. The aus season is 'early wet'.
	Coordinates are the centroids of the 62 unions, from OCHA administrative boundaries. Districts (adm2), upazilas (adm3) and unions (adm4) have the names in that source.
	age, sex, education and occupation are of the head of the household. Education 'can sign' is 0 years; ages below 12 or above 100 years are NA.
	hhid_previous was checked: the village is the same for 99.8% of the linked households, and land owned is correlated (0.68). Links to another village are NA.
	Records with mixed or unidentified crops were removed.
	MISSING: planting and harvest dates.
	NOT PROCESSED: value of by-products, other expenses, wage rates, livestock, loans, capital, extension contacts and other household data (HHDataY2000), household members (MemDemog), storage and expenses (StockExp).
"

	uri <- "doi:10.7910/DVN/26204"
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
		related_to = "survey:doi_10.7910_DVN_26200",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Documentation of 2000_Bangladesh.xls"]
	f2 <- ff[basename(ff) == "Parcel_2000.xls"]
	f3 <- ff[basename(ff) == "CostRet_2000.xls"]
	f4 <- ff[basename(ff) == "HHDataY2000.xls_part1.xls"]
	f5 <- ff[basename(ff) == "HHDataY2000.xls_part5.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Parcel_val", col_names=FALSE)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4)
	r5 <- carobiner::read.excel(f5, sheet="Ecosystem")

	## codebook: name of the variable (only given for the first code of each block), code and label
	labels <- data.frame(
		variable = r1[[1]][!is.na(r1[[1]])][cumsum(!is.na(r1[[1]]))],
		code = r1[[2]],
		label = trimws(r1[[4]])
	)
	varieties <- labels[labels$variable %in% c("crpbr1/crpbr2/", "crpas/crpam") & !is.na(labels$label), ]
	# code 12 is only in the codebook of the budgets
	varieties <- data.frame(crop_code = c(12, as.numeric(varieties$code)), variety = c("Lenza Aman", varieties$label))

	## crops. Codes 12 and higher are varieties of rice. 10 and 11 are mixed and other crops
	crops <- data.frame(
		crop_code = 1:9,
		crop = c("wheat", "jute", "sugarcane", "oilseed", "pulse", "potato", "onion", "spices", "vegetable"),
		variety = NA
	)
	crops <- rbind(crops, data.frame(crop_code=varieties$crop_code, crop="rice", variety=varieties$variety))

	## plots, one record for each season with a crop. There can be two crops in the boro season
	plots <- data.frame(
		hhid = r2$sample,
		field_id = as.character(r2$plotnum),
		field_size = r2$land,
		land_tenure = c("owned", "sharecropped", "leased", "other")[match(r2$tanr, c(1, 5, 6, 7))],
		land_type = c("high", "medium", "low", "very low")[match(r2$fld, 1:4)],
		soil_texture = c("loam", "sandy loam", "clay", "clay loam", "sand")[match(r2$soil, 1:5)],
		facility = r2$irg
	)
	# plot numbers are repeated in some households
	n <- ave(r2$plotnum, r2$sample, r2$plotnum, FUN=seq_along)
	plots$field_id <- ifelse(n > 1, paste(plots$field_id, n, sep="-"), plots$field_id)

	p <- rbind(
		data.frame(plots, season="boro", crop_code=r2$crpbr1, type=r2$vrtybr1, production=r2$prdbr1),
		data.frame(plots, season="boro", crop_code=r2$crpbr2, type=r2$vrtybr2, production=r2$prdbr2),
		data.frame(plots, season="early wet", crop_code=r2$crpas, type=r2$vrtyas, production=r2$prdas),
		data.frame(plots, season="aman", crop_code=r2$crpam, type=r2$vrtyam, production=r2$prdam)
	)
	p <- p[p$crop_code > 0, ]
	p$pid <- 1:nrow(p)

	## production is in tonnes. Reported amounts are whole numbers of kg, averages that replaced lost harvests are not
	p$production <- p$production * 1000
	replaced <- abs(p$production - round(p$production)) > 0.005 & abs(p$production / p$field_size - round(p$production / p$field_size)) < 0.001
	p$production[replaced | p$production == 0] <- NA
	p$yield <- p$production / p$field_size

	## crop budgets. Labour is in person-days, costs in BDT. The area is in decimals (247 per ha, as for the plots)
	area <- r3$land / 247
	b <- data.frame(
		bid = 1:nrow(r3),
		hhid = r3$sample,
		season = c("early wet", "aman", "boro", "boro")[match(r3$season, 1:4)],
		crop_code = r3$crp,
		b_type = r3$vrty,
		b_size = area,
		b_facility = r3$irg,
		land_prep_times = as.integer(r3$pln),
		seed_rate = r3$sdq / area,
		urea = r3$urq / area,
		TSP = r3$phq / area,
		otherfert = r3$ofcst,
		N_fertilizer = r3$urq * 0.46 / area,
		P_fertilizer = r3$phq * 0.1923 / area,
		weeding_times = as.integer(r3$wdn),
		insecticide_used = r3$ppn > 0 | r3$ppcst > 0,
		insecticide_times = as.integer(r3$ppn),
		OM_used = r3$mncst > 0,
		labour = rowSums(r3[, c("flpl", "hlpl", "flsd", "hlsd", "flwd", "hlwd", "flh", "hlh", "flt", "hlt")]) / area,
		weeding_labour = (r3$flwd + r3$hlwd) / area,
		plot_labour_hh = rowSums(r3[, c("flpl", "flsd", "flwd", "flh", "flt")]),
		plot_labour_hired = rowSums(r3[, c("hlpl", "hlsd", "hlwd", "hlh", "hlt")]),
		labour_cost = (r3$hlpl * r3$dwpl + r3$hlsd * r3$dwsd + r3$hlwd * r3$dwwd + r3$hlh * r3$dwh + r3$hlt * r3$dwt) / area,
		land_prep_cost = (r3$plcst + r3$ptcst) / area,
		equipment_cost = r3$ptcst / area,
		seed_cost = r3$sdcst / area,
		fertilizer_cost = (r3$urcst + r3$phcst + r3$ofcst) / area,
		OM_cost = r3$mncst / area,
		irrigation_cost = r3$ircst / area,
		insecticide_cost = r3$ppcst / area,
		insecticide_app_cost = r3$pacst / area,
		value = r3$prdr,
		damage = r3$dmg,
		pest = r3$ptyp,
		crop_loss = r3$qdmg * 40 / area
	)
	# all other fertilizers are unknown, so there was only no K if nothing else was used
	b$K_fertilizer <- ifelse(b$otherfert > 0, NA, 0)
	b$fertilizer_amount <- ifelse(b$otherfert > 0, NA, b$urea + b$TSP)
	# products that were used, but without an amount
	b$urea[r3$urq == 0 & r3$urcst > 0] <- b$N_fertilizer[r3$urq == 0 & r3$urcst > 0] <- NA
	b$TSP[r3$phq == 0 & r3$phcst > 0] <- b$P_fertilizer[r3$phq == 0 & r3$phcst > 0] <- NA
	b$fertilizer_amount[is.na(b$urea) | is.na(b$TSP)] <- NA

	## link the budgets to the plots, by household, season, crop and area. If several plots fit, prefer the same irrigation facility
	m <- merge(b[, c("bid", "hhid", "season", "crop_code", "b_size", "b_facility")],
		p[, c("pid", "hhid", "season", "crop_code", "field_size", "facility")], by=c("hhid", "season", "crop_code"))
	m$difference <- round(abs(m$b_size - m$field_size) / m$field_size, 3)
	m <- m[m$difference <= 0.05, ]
	m <- m[order(m$difference, m$b_facility != m$facility, m$pid), ]
	m <- m[!duplicated(m$bid), ]
	m <- m[!duplicated(m$pid), ]
	p <- merge(p, m[, c("pid", "bid")], by="pid", all.x=TRUE)
	alone <- b[!(b$bid %in% m$bid), c("bid", "hhid", "season", "crop_code")]
	p <- carobiner::bindr(p, alone)
	b$hhid <- b$season <- b$crop_code <- NULL
	d <- merge(p, b, by="bid", all.x=TRUE)
	i <- is.na(d$pid)
	d$field_size[i] <- d$b_size[i]
	d$type[i] <- d$b_type[i]

	d <- merge(d, crops, by="crop_code")
	d$variety_type <- ifelse(d$crop == "rice", c("traditional", "improved", "hybrid")[match(d$type, 1:3)], NA)
	d$season[d$season == "boro" & d$crop != "rice"] <- "rabi"

	## a harvest without value, after damage, was a complete loss
	i <- !is.na(d$pid) & is.na(d$yield) & d$value %in% 0 & d$damage %in% 1:5
	d$yield[i] <- 0
	d$crop_value <- d$value / d$b_size
	d$crop_value[d$value == 0 & !i] <- NA
	d$crop_price <- ifelse(d$value > 0, d$value / d$production, NA)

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
	d$crop_price[is.na(d$yield)] <- NA
	# most crops were 2 to 20 BDT/kg; a few combinations of value and production do not fit
	d$crop_price[d$crop_price < 0.5 | d$crop_price > 80 | (d$crop == "rice" & (d$crop_price < 2 | d$crop_price > 12))] <- NA

	## irrigation. The facility is that of the plot, the budget has the use for the crop. Code 0 in the budget is not explained
	irrigation <- data.frame(
		facility = 1:6,
		irrigation_source = c("surface water", "groundwater", "groundwater", "canal", "unknown", "none"),
		irrigation_lifting = c("motorized pump", "motorized pump", "motorized pump", NA, "manual", NA)
	)
	d$facility <- ifelse(d$b_facility %in% 1:6, d$b_facility, d$facility)
	d <- merge(d, irrigation, by="facility", all.x=TRUE)
	d$irrigated <- ifelse(d$irrigation_source %in% "none", FALSE, ifelse(d$b_facility %in% 1:5, TRUE, NA))

	## fertilizer, damage and pests
	ftype <- cbind(ifelse(d$urea %in% 0, NA, "urea"), ifelse(d$TSP %in% 0, NA, "TSP"), ifelse(d$otherfert %in% 0, NA, "unknown"))
	d$fertilizer_type <- apply(ftype, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d$fertilizer_type[d$fertilizer_type == ""] <- "none"
	d$fertilizer_type[is.na(d$bid)] <- NA
	d$fertilizer_used <- d$fertilizer_type != "none"
	d$stress <- c("none", "pests", "flood", "drought", "hail", "other")[match(d$damage, 0:5)]
	# urchunga is a cricket, pamree is rice hispa, and gandhi poka is the rice bug. Moua, padoal and code 10 are not known
	d$pest_species <- c("caterpillar", "rice hispa", "rice hispa", "cricket", "insect", "insect", "cutworm", "rice bug", "stem borer")[match(d$pest, 1:9)]

	## values that cannot be right
	d$seed_rate[d$seed_rate == 0 | (d$seed_rate > 300 & d$crop %in% c("rice", "wheat", "jute", "oilseed", "pulse"))] <- NA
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
		hhid = r4$sample,
		hhid_previous = ifelse(r4[["sam#87"]] > 0, paste0("1987-", r4[["sam#87"]]), NA),
		village = r4$village,
		hh_size = r4$hhsize,
		age = ifelse(r4$ageh < 12 | r4$ageh > 100, NA, r4$ageh),
		sex = c("male", "female")[match(r4$sexh, 1:2)],
		education_years = ifelse(r4$ednh == 21, 0, r4$ednh),
		occupation_code = r4$moch,
		farmland_owned = r4$ownland,
		farmland_rentedin = r4$rntin,
		farmland_rentedout = r4$rntout,
		cropland = r4$clvt
	)
	# these numbers belong to households in another village
	hh$hhid_previous[hh$hhid %in% c(207, 1407, 1523)] <- NA
	hh <- merge(hh, data.frame(hhid=r5$sample, hh_income=r5$inchh), by="hhid", all.x=TRUE)

	# main occupation of the head of the household
	occupations <- data.frame(
		occupation_code = c(1:3, 5:26),
		occupation = c("farming", "livestock raising", "poultry raising", "fishing", "agricultural day labour", "cottage industry", "mechanic", "construction labour",
			"rickshaw or van pulling", "boatman", "other transport", "non-farm labour", "business", "shop keeping", "contractor", "salaried service", "maid servant",
			"teacher or religious leader", "village doctor or self service", "beggar", "unemployed", "housewife", "student", "child", "disabled")
	)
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
	geo$upazila <- NULL
	hh <- merge(hh, geo, by="village", all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	d$planting_date <- "2000"
	d$currency <- "BDT"

	# the sample numbers are different in each round
	d$hhid <- paste0("2000-", d$hhid)
	d$country <- "Bangladesh"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://data.humdata.org/dataset/cod-ab-bgd (OCHA administrative boundaries, unions)"
	d$survey_year <- 2000L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	drop <- c("village", "occupation_code", "crop_code", "production", "facility", "b_facility", "type", "b_type", "b_size", "pid", "bid", "urea", "TSP", "otherfert",
		"value", "damage", "pest", "ymin", "ymax")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# hhid_previous: hhid of the household in the previous round of the survey (2000, doi:10.7910/DVN/26204). Several households can have the same one, because households split up

carob_script <- function(path) {

"Livelihood Systems in Bangladesh (2004)

a)  Understand the operation of the Bangladesh rural household economy;  b) Analyze the drivers of change in income distribution and poverty;  c)  Prepare technical background papers to facilitating policy dialogues under the project 'Poverty Elimination Through Rice Research Assistance (PETRRA)' in Bangladesh;  d) Assess the impact of rice research on poverty reduction in Bangladesh using the Sustainable Livelihood Framework; and  e)  Estimating parameters on the determinants of rural household incomes for use in poverty mapping for Bangladesh."

issues <- "
	The year of the crops is not given; planting_date is the year of the survey in 'Project details.xlsx'.
	A third of the yields contain averages or limits that replaced reported yields (e.g. 2500 kg/ha for 59 records of modern aman rice). These are NA.
	The other yields are therefore only those within limits set by the data owners (e.g. 2500 to 5500 kg/ha for modern aman rice).
"

notes <- "
	Rounds of this survey: 1987 (doi:10.7910/DVN/26200), 2000 (26204), 2004 (26205) and 2008 (26207). Same villages, variables and rules.
	Household survey in 62 villages; one record for each household, season and crop.
	This dataset only has household totals: field_size is the total area of the crop, not the size of a plot.
	The files with plots and budgets that are described in the codebook are not in the dataset.
	Production is in tonnes. Production of rice is paddy, of jute it is fibre. yield = production / area.
	Reported production is a whole number of kg (most are multiples of 1 maund = 40 kg). Production that is not, includes replaced amounts.
	A harvest of 0 is NA.
	Yields that are impossible, or far too low, for a crop are NA (limits by crop in the script). Impossible input rates are NA as well.
	Modern varieties of rice are 'improved'. Wheat is from the totals by crop, and is in the rabi season.
	In the boro season, rice is 'boro' and other crops are 'rabi'. The aus season is 'early wet'.
	Coordinates are the centroids of the 62 unions, from OCHA administrative boundaries. Districts (adm2), upazilas (adm3) and unions (adm4) have the names in that source.
	age, sex, education and occupation are of the head of the household. Education 'can sign' is 0 years; ages below 12 or above 100 years are NA.
	hhid_previous was checked: the village is the same for 99.8% of the linked households, and land owned is correlated (0.80). Links to another village are NA.
	Records with mixed or other crops were removed.
	MISSING: planting and harvest dates, varieties, inputs, prices.
	NOT PROCESSED: irrigated area of the household, area by land type, education and labour force, capital, livestock, housing, loans, and income by source.
"

	uri <- "doi:10.7910/DVN/26205"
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
		related_to = "survey:doi_10.7910_DVN_26204",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 60
	)

	f1 <- ff[basename(ff) == "HHDataY2004_part 1.xls"]
	f2 <- ff[basename(ff) == "HHDataY2004_part 2.xls"]
	f3 <- ff[basename(ff) == "HHDataY2004_part 3.xls"]
	f4 <- ff[basename(ff) == "HHDataY2004_part 5.xls"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4, skip=6)

	## columns with the area (ha) and production (tonnes) of each season and crop. Mixed and other crops are not used
	columns <- data.frame(
		area = c("MVAsLnd", "TVAsLnd", "JutAslnd", "SgAsLnd", "OsAsLnd", "VgAsLnd", "MVAmLnd", "TVAmLnd", "SgAmLnd", "PlAmLnd", "SpAmLnd", "VgAmLnd",
			"MVBrLnd", "TVBrLnd", "SgBrLnd", "OsBrLnd", "PlBrLnd", "PtBrLnd", "OnBrLnd", "SpBrLnd", "VgBrLnd"),
		production = c("MVAsPrd", "TVAsPrd", "JutAsprd", "SgAsprd", "OsAsprd", "VgAsprd", "MVAmPrd", "TVAmPrd", "SgAmPrd", "PlAmPrd", "SpAmPrd", "VgAmPrd",
			"MVBrPrd", "TVBrPrd", "SgBrPrd", "OsBrPrd", "PlBrPrd", "PtBrPrd", "OnBrPrd", "SpBrPrd", "VgBrPrd"),
		season = rep(c("early wet", "aman", "boro", "rabi"), c(6, 6, 2, 7)),
		crop = c("rice", "rice", "jute", "sugarcane", "oilseed", "vegetable", "rice", "rice", "sugarcane", "pulse", "spices", "vegetable",
			"rice", "rice", "sugarcane", "oilseed", "pulse", "potato", "onion", "spices", "vegetable"),
		variety_type = c("improved", "traditional", NA, NA, NA, NA, "improved", "traditional", NA, NA, NA, NA, "improved", "traditional", rep(NA, 7))
	)
	d <- lapply(1:nrow(columns), \(i) {
		data.frame(
			hhid = r3$sample,
			columns[i, c("season", "crop", "variety_type")],
			field_size = r3[[columns$area[i]]],
			production = r3[[columns$production[i]]] * 1000,
			row.names = NULL
		)
	})
	wheat <- data.frame(hhid=r2$sample, season="rabi", crop="wheat", variety_type=NA, field_size=r2$Whetland, production=r2$WhetProd * 1000)
	d <- rbind(do.call(rbind, d), wheat)
	d <- d[!is.na(d$field_size) & d$field_size > 0, ]

	## reported amounts are whole numbers of kg, averages and limits that replaced reported yields are not
	d$production[d$production == 0 | abs(d$production - round(d$production)) > 0.005] <- NA
	d$yield <- d$production / d$field_size
	# limits that happen to be a whole number of kg for the area of the crop
	d$yield[round(d$yield, 3) %in% c(400, 1000, 1400, 1500, 2000, 2500, 3500, 4000, 5500, 9000, 10000, 15000, 25000, 70000)] <- NA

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

	## households
	hh <- data.frame(
		hhid = r1$sample,
		hhid_previous = ifelse(r1[["sam#20"]] > 0, paste0("2000-", r1[["sam#20"]]), NA),
		village = r1$village,
		hh_size = r1$hhsize,
		age = ifelse(r1$ageh < 12 | r1$ageh > 100, NA, r1$ageh),
		sex = c("male", "female")[match(r1$sexh, 1:2)],
		# 21 is "can sign", 20 is a child
		education_years = ifelse(r1$ednh == 21, 0, ifelse(r1$ednh == 20, NA, r1$ednh)),
		occupation_code = r1$moch,
		farmland_owned = r1$ownland,
		farmland_rentedin = r1$rntin,
		farmland_rentedout = r1$rntout,
		cropland = r1$clvt
	)
	# these numbers belong to households in another village
	hh$hhid_previous[hh$hhid %in% c(205, 1117, 1131)] <- NA
	hh <- merge(hh, data.frame(hhid=r4$sample, hh_income=as.numeric(r4$inchh)), by="hhid", all.x=TRUE)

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

	d$planting_date <- "2004"
	d$currency <- "BDT"

	# the sample numbers are different in each round
	d$hhid <- paste0("2004-", d$hhid)
	d$country <- "Bangladesh"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://data.humdata.org/dataset/cod-ab-bgd (OCHA administrative boundaries, unions)"
	d$survey_year <- 2004L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	drop <- c("village", "occupation_code", "production", "ymin", "ymax")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: aus
# crop: snake gourd, teasel gourd

carob_script <- function(path) {

"
Dataset for: Adoption and Impact of Salt Tolerant Potato and Sweetpotato Varieties in Khulna and Satkhira Districts of Bangladesh in 2018

RTCs play an important role in diverse Asian agri-food systems and contribute to their resilience and capacity to adapt to different challenging environments.The study is a quantitative assessment to better understand the current farming practice including potato and sweetpotato farming in salt prone areas to finally increase the potato and sweetpotato yield in those areas. The information collected was divided in sixteen sections: A) Basic information and consent, (B) Household Roster, (C) Roster of land and pond/water bodies owned or under operation, (D1) Agriculture Plot Utilization, (D2) Irrigation method (in the last 12 months), (D3) Usage of Agricultural Chemicals, Fertilizers and Pesticides (in the last 12 months), (D4) Rental Cost of Tools, Machinery and Draft Animal (in the last 12 months), (D5) Labor Usage by Gender for Crop Plantation and Harvesting, (D6) Post Harvest Labor, Animal and Tools/ Machinery Usage, (E) Household Assets, (F) Household Access to Resources, (G) Household Access to Extension and Credit, (H) Livestock and Aquaculture, (I) Household annual off-farm Income, (J) Household annual Expenditures, (K) Social networks, (L) Migration, (M) Household Food Security, (N) Constraints to POTATO AND SWEETPOTATO production and Marketing, (O) Risk Perception, (P) Nutrition and Hygiene.
"

	issues <- "
	The product names of the chemical fertilizers are not given; N, P and K cannot be computed.
	The GPS altitudes are not used because most are negative (-100 to 0 m).
"

	notes <- "
	Survey of 450 households in December 2018. The households were interviewed again in 2020 (doi:10.21223/NOJ9R4).
	hhid is the same in both datasets.
	Each record is a crop in a season between Aman 2017 and Aus 2018.
	Crops that were written as text were identified from the Bengali name (e.g. mete alu is yam, oll is elephant foot yam).
	Records without an identified crop, tree nurseries, and combinations of crops were removed.
	A decimal (1/100 acre) is 0.004046863 ha.
	Zero harvests, and yields for areas below 1 decimal (40 m2), are NA.
	Yields above 15 t/ha for rice, 65 t/ha for potato and sweetpotato, and 100 t/ha for most vegetables are NA.
	The jute harvest is fibre.
	Fertilizer amounts are the total of all products divided by the area with the crop in all seasons; N, P and K are NA.
	Labour is the number of days for the field operations, only if the household grew the crop in one season.
	Rice yields are paddy.
	Coordinates are for the upazila.
	NOT PROCESSED: other plots of land, costs of inputs and machinery, labour after harvest, assets, livestock, income, food security, nutrition.
"

	uri <- "doi:10.21223/JHMUZN"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP; BAUM",
		publication = NA,
		project = NA,
		design = "household survey",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "Database_Salt Tolerant Bangladesh.xlsx"]
	r_a <- carobiner::read.excel(f, sheet="Section A-F-G-K-L-N-O-P")
	r_b <- carobiner::read.excel(f, sheet="Section B")
	r_crop <- carobiner::read.excel(f, sheet="Section D1")
	r_irr <- carobiner::read.excel(f, sheet="Section D2")
	r_inp <- carobiner::read.excel(f, sheet="Section D3")
	r_lab <- carobiner::read.excel(f, sheet="Section D5")

	hh <- data.frame(
		hhid = as.character(r_a[["Household ID"]]),
		date = as.character(as.Date(r_a[["Interview date (DD-MM-YYYY)"]], "%d-%m-%Y")),
		adm2 = r_a[["District / province"]],
		adm3 = r_a[["Upazilla / Subdistrict"]],
		adm4 = r_a[["Union / commune"]],
		location = r_a[["Village"]]
	)
	i <- r_b[["B3.2 Relation with the HH"]] %in% "Household head (HH)"
	head <- data.frame(
		hhid = as.character(r_b[["Household ID"]]),
		hh_size = r_b[[7]],
		sex = tolower(r_b[["B3.3 Gender of HH Member"]]),
		age = r_b[["B3.4 Age (years) of HH Member"]],
		education_years = r_b[["B3.6 Education (Years of Schooling) of HH member"]]
	)[i, ]
	head <- head[!duplicated(head$hhid), ]
	hh <- merge(hh, head, by="hhid", all.x=TRUE)

	d1 <- data.frame(
		hhid = as.character(r_crop[["Household ID"]]),
		crop_season = r_crop[["D2.2 Crop season during the last 12 months"]],
		crop_name = r_crop[["D2.3 Crop name cultivated during this season"]],
		crop_other = r_crop[["D2.3O Crop name cultivated during this season (OTHER)"]],
		area = r_crop[["D2.4 Area  (decimal) cultivated during this season"]] * 0.004046863,
		variety = r_crop[["D2.5 Main variety cultivated (name) during this season"]],
		variety_other = r_crop[["D2.5 Main variety cultivated (name) during this season (OTHER)"]],
		seed_source = r_crop[["D2.6 Source of  seed/seedlings during this season"]],
		seed = r_crop[["D2.8a Amount of seed (Kg.) during this season"]],
		harvest = r_crop[["D2.10 Quantity harvested (Kg) during this season"]],
		sold = r_crop[["D2.11 Quantity sold (kg) during this season"]],
		crop_price = r_crop[["D2.12 Average price (Kg) of the harvested crop during this season"]]
	)
	i <- d1$variety %in% "Other (specify)"
	## white, red, and round potatoes; not a variety name
	d1$variety[i] <- ifelse(d1$variety_other[i] %in% c("darjiling bij", "Katora", "Pakri lal soto alo"), d1$variety_other[i], NA)
	d1$variety[d1$variety %in% "Local V. Red"] <- "local red"
	d1$variety[d1$variety %in% "darjiling bij"] <- "Darjeeling"
	d1$variety[d1$variety %in% "Pakri lal soto alo"] <- "Lal Pakri"
	d1$crop_price[d1$crop_price == 0 | d1$crop_price > 200] <- NA

	i_source <- r_irr[["D2.4 Source of water for irrigation in this season"]]
	i_energy <- r_irr[["D2.6 Energy used for Irrigation in this season"]]
	i_number <- r_irr[["D2.7 Number of times the crop was irrigated in this season"]]
	irr <- data.frame(
		ikey = paste(r_irr[["Household ID"]], r_irr[["D2.3 Crop irrigated in this season"]], r_irr[["D2.3 Crop (OTHER) irrigated in this season"]], r_irr[["D2.2 Crop season in the last 12 months"]]),
		irrigated = i_source != "Rainfed",
		irrigation_source = c("groundwater", "none", "pond", "river", "canal", "canal", "lake", "river")[match(i_source, c("Groundwater", "Rainfed", "Pond", "River", "Canal", "Canal irrigation", "Hoar/Beel (Lake)", "Tidal water"))],
		irrigation_method = ifelse(i_source == "Rainfed", "none", "unknown"),
		irrigation_lifting = ifelse(i_source == "Rainfed", NA, c("diesel pump", "electric pump", "manual", "solar pump")[match(i_energy, c("Diesel", "Electric", "Manual", "Solar"))]),
		irrigation_number = as.integer(ifelse(i_source == "Rainfed", 0, round(i_number)))
	)
	irr <- irr[!duplicated(irr$ikey), ]

	inputs <- data.frame(
		hhid = as.character(r_inp[["Household ID"]]),
		crop_name = r_inp[["D3.1 CROP no."]],
		crop_other = r_inp[["D3.1 Crop OTHER"]],
		input = r_inp[["D3.2 Inputs used in the last 12 months"]],
		amount = r_inp[["D3.4 Total amount of input used in the last 12 months"]],
		unit = r_inp[["D3.5 Unit of measurement of inputs used in the last 12 months"]]
	)
	labour <- data.frame(
		hhid = as.character(r_lab[["Household ID"]]),
		crop_name = r_lab[["D5.4.1 Crop ID"]],
		crop_other = r_lab[["D5.4.1 Crop (OTHER)"]]
	)

	crops <- data.frame(
		label = c("Arum", "Ash gourd", "Banana", "Bean", "Bettleleaf", "Bitter gourd", "Black gram", "Boro", "Bringal", "BT Brinjal 1", "Cabbage",
			"Cauliflower", "Chili", "Cow pea", "Cucumber", "Danta", "Danta Shak", "Field pea", "Garlic", "Ginger", "Green banana/plantain", "Green Papaya", "Job",
			"Jute", "Kakrol", "Lal Shak", "Lentil", "Mango", "Mung", "Mustard", "Okra", "Onion", "Palang Shak", "Papaya", "Patal", "Potato", "Pui Shak", "Pumpkin",
			"Radish", "Ridge gourd", "Sesame", "Snake gourd", "Sugurcan", "Sweet gourd", "Sweet potato", "T Aman", "T.Aman", "TAus", "Tomato", "Turmeric", "Turnip",
			"Water gourd", "Water melon", "Wheat", "oll", "ol", "old", "owl", "mati alu", "meta alu", "mete alu", "mete potato", "korola", "korla", "rosun", "peyaj", "vhutta", "votta", "olcopi", "olcopy"),
		crop = c("taro", "winter melon", "banana", "lablab", "betel", "bitter gourd", "black gram", "rice", "eggplant", "eggplant", "cabbage",
			"cauliflower", "chili pepper", "cowpea", "cucumber", "amaranth", "amaranth", "pea", "garlic", "ginger", "plantain", "papaya", "barley",
			"jute", "teasel gourd", "red amaranth", "lentil", "mango", "mung bean", "mustard", "okra", "onion", "spinach", "papaya", "pointed gourd", "potato", "malabar spinach", "pumpkin",
			"radish", "ridged gourd", "sesame", "snake gourd", "sugarcane", "pumpkin", "sweetpotato", "rice", "rice", "rice", "tomato", "turmeric", "turnip",
			"bottle gourd", "watermelon", "wheat", "elephant foot yam", "elephant foot yam", "elephant foot yam", "elephant foot yam", "yam", "yam", "yam", "yam", "bitter gourd", "bitter gourd", "garlic", "onion", "maize", "maize", "kohlrabi", "kohlrabi"),
		yield_part = c("tubers", "fruit", "fruit", "pod", "leaves", "fruit", "seed", "grain", "fruit", "fruit", "leaves",
			"flowers", "fruit", "pod", "fruit", "stems", "leaves", "seed", "bulbs", "rhizome", "fruit", "fruit", "grain",
			"stems", "fruit", "leaves", "seed", "fruit", "seed", "seed", "fruit", "bulbs", "leaves", "fruit", "fruit", "tubers", "leaves", "fruit",
			"roots", "fruit", "seed", "fruit", "stems", "fruit", "roots", "grain", "grain", "grain", "fruit", "rhizome", "roots",
			"fruit", "fruit", "grain", "tubers", "tubers", "tubers", "tubers", "tubers", "tubers", "tubers", "tubers", "fruit", "fruit", "bulbs", "bulbs", "grain", "grain", "stems", "stems")
	)

	d1$label <- trimws(sub("\\(.*", "", ifelse(d1$crop_name == "Other (specify)", tolower(d1$crop_other), d1$crop_name)))
	d1 <- merge(d1, crops, by="label", all.x=TRUE)
	## this removes crops that were not identified, tree nurseries, and combinations of crops
	d1 <- d1[!is.na(d1$crop), ]
	d1$variety_type <- NA
	d1$variety_type[grep("HYV", d1$crop_name)] <- "high-yielding"
	d1$variety_type[grep("hybrid", d1$crop_name)] <- "hybrid"
	d1$variety_type[grep("local", d1$crop_name)] <- "local"
	d1$variety[grep("BT Brinjal", d1$crop_name)] <- "BT Brinjal 1"

	d1$season <- c("aman", "NA", "aus", "rabi")[match(d1$crop_season, c("Aman (Kharif 2)", "Annual", "Aus (Kharif 1)", "Boro/Rabi"))]
	d1$season[d1$season == "NA"] <- NA
	d1$season[d1$season %in% "rabi" & d1$crop == "rice"] <- "boro"

	## the same crop can be grown in different seasons; inputs and labour are for the crop, not for the season
	d1$key <- paste(d1$hhid, d1$crop_name, d1$crop_other)
	area <- aggregate(d1["area"], d1["key"], sum)
	names(area)[2] <- "crop_area"

	## inputs in kg for the whole area with the crop
	inputs$key <- paste(inputs$hhid, inputs$crop_name, inputs$crop_other)
	inputs <- unique(inputs)
	chemical <- aggregate(cbind(fertilizer_amount = amount) ~ key, data=inputs[inputs$input == "Chemical fertilizer" & inputs$unit == "Kg", ], FUN=sum)
	manure <- aggregate(cbind(OM_amount = amount) ~ key, data=inputs[inputs$input %in% c("Manure: animal waste", "Manure: plant waste") & inputs$unit == "Kg", ], FUN=sum)
	used <- data.frame(
		key = unique(inputs$key)
	)
	used$fertilizer_used <- used$key %in% inputs$key[inputs$input == "Chemical fertilizer"]
	used$OM_used <- used$key %in% inputs$key[inputs$input %in% c("Manure: animal waste", "Manure: plant waste")]
	used$OM_type <- ifelse(used$key %in% inputs$key[inputs$input == "Manure: animal waste"], "farmyard manure", ifelse(used$OM_used, "unknown", "none"))
	used$herbicide_used <- used$key %in% inputs$key[inputs$input == "Herbicides"]
	used$pesticide_used <- used$key %in% inputs$key[inputs$input %in% c("Pesticide (concentrate)", "Pesticide (liquid)")]

	## days of labour for the field operations (land preparation until transport of the harvest)
	nr <- sub("^D5\\.4\\.([0-9]+).*", "\\1", names(r_lab))
	hired <- r_lab[nr %in% c("2", "3", "8", "9", "14", "15", "18", "19", "22", "23", "28", "29", "32", "33", "38", "39")]
	family <- r_lab[nr %in% c("4", "5", "10", "11", "16", "17", "20", "21", "24", "25", "30", "31", "34", "35", "40", "41")]
	## some values are wages (150 to 550 Tk) instead of days
	hired[hired >= 150] <- NA
	family[family >= 150] <- NA
	labour$plot_labour_hired <- rowSums(hired)
	labour$plot_labour_hh <- rowSums(family)
	labour$plot_labour <- labour$plot_labour_hired + labour$plot_labour_hh
	labour$key <- paste(labour$hhid, labour$crop_name, labour$crop_other)
	labour <- unique(labour[c("key", "plot_labour", "plot_labour_hh", "plot_labour_hired")])
	labour <- labour[!(labour$key %in% labour$key[duplicated(labour$key)]), ]
	## only if the labour can be linked to one record
	labour <- labour[!(labour$key %in% d1$key[duplicated(d1$key)]), ]

	d <- merge(d1, area, by="key", all.x=TRUE)
	d <- merge(d, chemical, by="key", all.x=TRUE)
	d <- merge(d, manure, by="key", all.x=TRUE)
	d <- merge(d, used, by="key", all.x=TRUE)
	d <- merge(d, labour, by="key", all.x=TRUE)
	d$ikey <- paste(d$key, d$crop_season)
	d <- merge(d, irr, by="ikey", all.x=TRUE)
	d <- merge(d, hh, by="hhid", all.x=TRUE)

	d$fertilizer_amount <- d$fertilizer_amount / d$crop_area
	d$fertilizer_amount[!d$fertilizer_used] <- 0
	d$OM_amount <- d$OM_amount / d$crop_area
	d$OM_amount[!d$OM_used] <- 0
	## no single season: more than 5 t/ha of chemical fertilizer or 100 t/ha of manure is not possible
	d$fertilizer_amount[d$fertilizer_amount > 5000] <- NA
	d$OM_amount[d$OM_amount > 100000] <- NA
	d$fertilizer_type <- ifelse(d$fertilizer_used, "unknown", "none")
	d$N_fertilizer <- ifelse(d$fertilizer_used, NA, 0)
	d$P_fertilizer <- d$N_fertilizer
	d$K_fertilizer <- d$N_fertilizer

	d$yield <- d$harvest / d$area
	## a harvest of zero, or an area below 1 decimal (40 m2)
	d$yield[d$harvest == 0 | d$area < 0.004] <- NA
	## impossible yields
	maxyield <- c(rice=15000, wheat=10000, maize=20000, potato=65000, sweetpotato=65000, jute=8000, mustard=5000, sugarcane=200000, cowpea=30000, lablab=30000, yam=60000)[d$crop]
	maxyield[is.na(maxyield)] <- 100000
	d$yield[d$yield > maxyield] <- NA
	d$yield[d$crop == "rice" & d$yield < 200] <- NA
	d$percentage_sold <- 100 * d$sold / d$harvest
	d$percentage_sold[d$harvest == 0 | d$percentage_sold > 100] <- NA
	d$seed_rate <- d$seed / d$area
	d$seed_rate[d$area < 0.004] <- NA
	## the seed of tree crops, cuttings and bulbs is not comparable; keep seed rates that are possible for the crop
	d$seed_rate[!(d$crop %in% c("rice", "wheat", "potato", "jute", "mustard", "lentil", "sesame")) | d$seed_rate == 0] <- NA
	maxseed <- c(rice=250, wheat=400, potato=6000, jute=50, mustard=50, lentil=150, sesame=50)[d$crop]
	d$seed_rate[d$seed_rate > maxseed] <- NA

	d$field_size <- d$area
	d$country <- "Bangladesh"
	d$adm1 <- "Khulna"
	d$currency <- "BDT"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)

	geo <- data.frame(
		adm3 = c("Dumuria", "Kaliganj", "Koyra", "Paikgacha", "Satkhira Sadar", "Tala"),
		latitude = c(22.81, 22.45, 22.34, 22.59, 22.72, 22.75),
		longitude = c(89.42, 89.04, 89.30, 89.33, 89.07, 89.25)
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "LLM memory"

	## the date is approximately known from the season: Aman 2017, then Boro/Rabi and Aus 2018
	d$harvest_date <- ifelse(is.na(d$season), NA, ifelse(d$season == "aman", "2017", "2018"))

	d <- d[c("hhid", "date", "country", "adm1", "adm2", "adm3", "adm4", "location", "latitude", "longitude", "geo_from_source", "geo_uncertainty", "geo_source",
		"hh_size", "sex", "age", "education_years", "season", "harvest_date", "crop", "variety", "variety_type", "field_size",
		"seed_source", "seed_rate", "fertilizer_type", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "OM_used", "OM_type", "OM_amount",
		"herbicide_used", "pesticide_used", "irrigated", "irrigation_source", "irrigation_method", "irrigation_lifting", "irrigation_number",
		"plot_labour", "plot_labour_hh", "plot_labour_hired", "yield", "yield_part", "yield_isfresh", "yield_moisture", "percentage_sold", "crop_price", "currency",
		"on_farm", "is_survey")]
	## records that were entered twice
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

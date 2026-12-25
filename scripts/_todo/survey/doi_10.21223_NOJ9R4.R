# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: aus

carob_script <- function(path) {

"
Dataset for: Adoption and Impact of Salt Tolerant Potato and Sweetpotato Varieties in Khulna and Satkhira Districts of Bangladesh in 2020

Roots and tuber crops (RTCs) play an important role in diverse Asian agri-food systems and contribute to their resilience and capacity to adapt to different challenging environments.The study is a quantitative assessment to better understand the current farming practice including potato and sweetpotato farming in salt prone areas to finally increase the potato and sweetpotato yield in those areas. The information collected was divided in sixteen sections: A) Basic information and consent, (B) Household Roster, (C) Roster of land and pond/water bodies owned or under operation, (D1) Agriculture Plot Utilization, (D2) Irrigation method (in the last 12 months), (D3) Usage of Agricultural Chemicals, Fertilizers and Pesticides (in the last 12 months), (D4) Rental Cost of Tools, Machinery and Draft Animal (in the last 12 months), (D5) Labor Usage by Gender for Crop Plantation and Harvesting, (D6) Post Harvest Labor, Animal and Tools/ Machinery Usage, (E) Household Assets, (F) Household Access to Resources, (G) Household Access to Extension and Credit, (H) Livestock and Aquaculture, (I) Household annual off-farm Income, (J) Household annual Expenditures, (K) Social networks, (L) Migration, (M) Household Food Security, (N) Constraints to POTATO AND SWEETPOTATO production and Marketing, (O) Risk Perception, (P) Nutrition and Hygiene, (Q) Knowledge, exposure and behavioral responses to Covid-19, (R) Labour and other inputs use in the last harvest and transplant, (S) Potato and Sweet potato and last cyclone (Amphan) related information.
"

	issues <- "
	The product names of the chemical fertilizers are not given; N, P and K cannot be computed.
	Only rice, jute, eggplant, potato and sweetpotato were recorded in 2020.
"

	notes <- "
	Second round of a household survey: 440 of the 450 households interviewed in 2018 (doi:10.21223/JHMUZN), in December 2020.
	hhid is the household ID of the first round, so that it is the same in both datasets.
	Each record is a crop in a season between August 2019 and July 2020.
	Many households received seed potato and sweetpotato vines, and training, from the project; most sweetpotato plots are very small.
	Cyclone Amphan (May 2020) affected 356 of the households.
	A decimal (1/100 acre) is 0.004046863 ha.
	Zero harvests, and yields for areas below 1 decimal (40 m2), are NA.
	Yields above 15 t/ha for rice, 65 t/ha for potato and sweetpotato, and 100 t/ha for most vegetables are NA.
	The jute harvest is fibre.
	Fertilizer amounts are the total of all products divided by the area with the crop in all seasons; N, P and K are NA.
	Labour is the number of days for the field operations, only if the household grew the crop in one season.
	Rice yields are paddy.
	Coordinates are for the upazila.
	NOT PROCESSED: Covid-19 and cyclone questions, land, costs, labour after harvest, assets, livestock, income, food security, nutrition.
"

	uri <- "doi:10.21223/NOJ9R4"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; BAUM",
		related_to = "overlaps:doi:10.21223/JHMUZN",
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

	r_b <- carobiner::read.excel(ff[basename(ff) == "02-Household Demographics, Roster.xlsx"])
	r_crop <- carobiner::read.excel(ff[basename(ff) == "04-Plot Utilization and Irrigation Methods, Roster.xlsx"])
	r_inp <- carobiner::read.excel(ff[basename(ff) == "05-Inputs, tools-animal rentals and labour costs, Roster.xlsx"])
	r_lab <- r_inp

	i <- r_b[["B3.2 Relation with the HH"]] %in% "Household head (HH)"
	head <- data.frame(
		hhid = as.character(r_b[["Baseline Household ID"]]),
		hh_size = r_b[["B1. Total households members"]],
		sex = tolower(r_b[["B3.3 Gender of HH Member"]]),
		age = r_b[["B3.4 Age (years) of HH Member"]],
		education_years = r_b[["B3.6 Education of HH member"]]
	)[i, ]
	head <- head[!duplicated(head$hhid), ]
	hh <- data.frame(
		hhid = as.character(r_b[["Baseline Household ID"]]),
		date = as.character(as.Date(r_b[["Interview date (DD-MM-YYYY)"]])),
		adm2 = r_b[["District / province"]],
		adm3 = r_b[["Upazilla / Subdistrict"]],
		adm4 = r_b[["Union / commune"]],
		location = r_b[["Village"]]
	)
	hh <- hh[!duplicated(hh$hhid), ]
	hh <- merge(hh, head, by="hhid", all.x=TRUE)

	i_source <- r_crop[["D2.4 Source of water"]]
	i_energy <- r_crop[["D2.6 Energy used for Irrigation in this season"]]
	i_number <- r_crop[["D2.7 Number of iirrigation"]]
	d1 <- data.frame(
		hhid = as.character(r_crop[["Baseline Household ID"]]),
		crop_season = r_crop[["D2.2 Crop season"]],
		crop_name = r_crop[["D2.3 Crop irrigated"]],
		crop_other = r_crop[["D2.3O. Crop (OTHER) irrigated"]],
		area = r_crop[["D2.4 Cultivated area"]] * 0.004046863,
		variety = r_crop[["D2.5 Main variety"]],
		variety_other = tolower(r_crop[["D2.5 Other variety"]]),
		seed_source = r_crop[["D2.6 Seed source"]],
		seed_other = r_crop[["D2.6 Other seed source"]],
		seed = r_crop[["D2.8a Amount of seed (Kg.)"]],
		harvest = r_crop[["D2.10 Quantity harvested (Kg)"]],
		sold = r_crop[["D2.11 Quantity sold (kg)"]],
		crop_price = r_crop[["D2.12 Price (Kg) of the harvested crop"]],
		irrigated = i_source != "Rainfed",
		irrigation_source = c("groundwater", "none", "pond", "river", "canal", "canal", "lake", "river")[match(i_source, c("Groundwater", "Rainfed", "Pond", "River", "Canal", "Canal irrigation", "Hoar/Beel (Lake)", "Tidal water"))],
		irrigation_method = ifelse(i_source == "Rainfed", "none", "unknown"),
		irrigation_lifting = ifelse(i_source == "Rainfed", NA, c("diesel pump", "electric pump", "manual", "solar pump")[match(i_energy, c("Diesel", "Electric", "Manual", "Solar"))]),
		irrigation_number = as.integer(ifelse(i_source == "Rainfed", 0, round(i_number)))
	)
	d1 <- d1[!is.na(d1$area), ]
	d1$variety[d1$variety %in% "Other (specify)"] <- NA
	## white, red, and local potatoes are not variety names
	for (i in c("70", "72", "73", "74", "78")) {
		d1$variety[d1$crop_name == "Potato" & grepl(i, d1$variety_other)] <- paste0("BARI Alu-", i)
	}
	d1$variety[d1$variety %in% "BARI Potato -46"] <- "BARI Alu-46"
	d1$variety[d1$variety %in% "Local V. Red"] <- "local red"
	d1$variety[d1$variety_other %in% "clasic"] <- "Classic"
	d1$variety[grep("dar[jg]iling", d1$variety_other)] <- "Darjeeling"
	## Prodipan is the NGO that distributed the seed
	d1$seed_source[grep("^prod", d1$seed_other)] <- "Other NGOs"
	d1$crop_price[d1$crop_price == 0 | d1$crop_price > 200] <- NA

	inputs <- data.frame(
		hhid = as.character(r_inp[["Baseline Household ID"]]),
		crop_name = r_inp[["D3.1 CROP no."]],
		crop_other = r_inp[["D3.1 Crop OTHER"]],
		input = r_inp[["D3.2 Inputs used"]],
		amount = r_inp[["D3.4 Amount of input use"]],
		unit = r_inp[["D3.5 Unit of inputs used"]]
	)
	inputs <- inputs[!is.na(inputs$input), ]
	labour <- data.frame(
		hhid = as.character(r_lab[["Baseline Household ID"]]),
		crop_name = r_lab[["D3.1 CROP no."]],
		crop_other = r_lab[["D3.1 Crop OTHER"]]
	)

	crops <- data.frame(
		label = c("Boro", "Bringal", "Jute", "Potato", "Sweetpotato", "T Aman", "T.Aman", "TAus"),
		crop = c("rice", "eggplant", "jute", "potato", "sweetpotato", "rice", "rice", "rice"),
		yield_part = c("grain", "fruit", "stems", "tubers", "roots", "grain", "grain", "grain")
	)

	d1$label <- trimws(sub("\\(.*", "", ifelse(d1$crop_name == "Other (specify)", tolower(d1$crop_other), d1$crop_name)))
	d1 <- merge(d1, crops, by="label", all.x=TRUE)
	## this removes crops that were not identified, tree nurseries, and combinations of crops
	d1 <- d1[!is.na(d1$crop), ]
	d1$variety_type <- NA
	d1$variety_type[grep("HYV", d1$crop_name)] <- "high-yielding"
	d1$variety_type[grep("hybrid", d1$crop_name)] <- "hybrid"
	d1$variety_type[grep("local", d1$crop_name)] <- "local"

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

	## the date is approximately known from the season: Aman 2019, then Boro/Rabi and Aus 2020
	d$harvest_date <- ifelse(is.na(d$season), NA, ifelse(d$season == "aman", "2019", "2020"))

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

# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# OM_type: household waste

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Enquête Multisectorielle Continue 2014

The Burkina Faso Enquête Multisectorielle Continue 2014 is the result of strong demand from the Government of Burkina Faso to have a coherent system allowing the production of indicators for monitoring the SCADD and the MDGs . The system should be designed so that the indicators produced are comparable and harmonized as far as possible with what is done internationally.  It was administered in 4 rounds between January and December 2014.
There is a main questionnaire with attached specialized modules implemented in one or more of the rounds. The additional specialized modules were administered to a subsample of the entire sample when a smaller sample is adequate. Administering the core questionnaire for the survey should take 30 minutes. Each additional modules will also be limited to about 30 minutes. The employment and consumption modules were administered in each round.
"

issues <- "
	The unit of the farmer's plot area is not given. It is taken as hectares.
	The usual values are 0.25, 0.5, 1 and 2, and the median ratio to the GPS area is 1.3.
	Most plots (26,782 records) only have that area; 4,512 records have a GPS area.
	No yield if the kg per unit is not plausible (1,216 harvests), e.g. a 100 kg sack of 1 kg.
	No yield for harvests of 0 kg (306) and unfinished harvests (651).
	No yield if a crop has two harvests on one plot (173 cases).
	Yields set to NA: 149 that are too high and 12 below 1 kg/ha (limits in the notes).
	The composition of NPK and 'DAP or other' is not known; N, P and K are NA if they were used.
	The part of roselle that was harvested is not known (leaves, calyces or seeds).
	The state of the harvest (threshed or not) is not asked.
	The date of planting and of harvest is not reported.
"

notes <- "
	One record for each crop on each plot in the 2014/15 season.
	field_size is the plot: GPS area if it was measured, else the farmer's estimate.
	Yield is the harvest divided by the area with the crop (field_size times the reported share of the plot).
	The harvest is the number of units times the kg per unit that the respondent gave.
	For harvests in kg, only records with a unit of 1 kg were used.
	expected_yield is the harvest divided by the share that was harvested, for unfinished harvests.
	Values per ha are NA if the crop area is below 0.005 ha.
	Highest yields: 10,000 kg/ha for grain, seed, leaves (not cabbage) and cotton, 100,000 for others.
	Fertilizer is for the plot, divided by the plot area. Sacks are 25, 50 or 100 kg.
	Burkina phosphate is phosphate rock. Fertilizer type 'unknown' is 'DAP or other'.
	N_splits is the number of fertilizer applications.
	insecticide_used is for 'pesticides', which are asked next to fungicides and herbicides.
	Coordinates are the centroid of the province; the public files have none.
	Oseille is roselle, jaxatu is african eggplant, souchet is tiger nut.
	Records of 'other' crops without a name (101) were removed.
	NOT PROCESSED: amounts of manure and pesticides, labor, input costs, stocks, use of the harvest, household sections.
"

	uri <- "doi:10.48529/e39g-m952"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Composer;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0,
		data_citation = "Institut National de la Statistique et de la Démographie. Enquête Multisectorielle Continue 2014. World Bank. https://doi.org/10.48529/e39g-m952"
	)

	na <- c("", ".a", ".A")
	rc <- read.csv(ff[basename(ff) == "emc2014_agri_caracteristiques_cultures.csv"], fileEncoding = "latin1", na.strings = na)
	rp <- read.csv(ff[basename(ff) == "emc2014_agri_caracteristiques_parcelles.csv"], fileEncoding = "latin1", na.strings = na)
	rg <- read.csv(ff[basename(ff) == "emc2014_agri_gps.csv"], fileEncoding = "latin1", na.strings = na)

	crops <- data.frame(
		name = c(
			"Mil", "Sorgho", "Riz Paddy", "Maïs", "Souchet", "Blé", "Fonio", "Niébé",
			"Voandzou", "Arachide", "Gombo", "Oseille", "Sésame", "Manioc", "Patate douce", "Pomme de terre",
			"Poivron", "Gingembre", "Girofle", "Menthe", "Epinard", "Céleri", "Persil", "Piment",
			"Melon", "Pastèque", "Laitue", "Chou", "Tomate", "Carotte", "Jaxatu", "Aubergine",
			"Oignon", "Concombre", "Courge", "Ail", "Haricot vert", "Calebassier", "Radis", "Navet",
			"Poireaux", "Amarante", "Coton", "Betterave", "Petits pois", "Taro", "Igname"
		),
		crop = c(
			"pearl millet", "sorghum", "rice", "maize", "tiger nut", "wheat", "fonio", "cowpea",
			"bambara groundnut", "groundnut", "okra", "roselle", "sesame", "cassava", "sweetpotato", "potato",
			"bell pepper", "ginger", "cloves", "mint", "spinach", "celery", "parsley", "chili pepper",
			"melon", "watermelon", "lettuce", "cabbage", "tomato", "carrot", "african eggplant", "eggplant",
			"onion", "cucumber", "squash", "garlic", "green bean", "bottle gourd", "radish", "turnip",
			"leek", "amaranth", "cotton", "beetroot", "pea", "taro", "yam"
		),
		part = c(
			"grain", "grain", "grain", "grain", "tubers", "grain", "grain", "seed",
			"seed", "seed", "fruit", NA, "seed", "roots", "roots", "tubers",
			"fruit", "rhizome", "flowers", "leaves", "leaves", "leaves", "leaves", "fruit",
			"fruit", "fruit", "leaves", "leaves", "fruit", "roots", "fruit", "fruit",
			"bulbs", "fruit", "fruit", "bulbs", "pod", "fruit", "roots", "roots",
			"leaves", "leaves", "bolls", "roots", "seed", "roots", "tubers"
		)
	)

	# plausible weight (kg) of one local unit
	units <- data.frame(
		name = c("Plat Yoruba", "Tine", "Sac moyen (50kg)", "Sac gros (100kg)"),
		low = c(1, 5, 15, 30),
		high = c(5, 40, 75, 150)
	)

### crops and harvests
	d <- data.frame(
		cluster = rc$zd,
		household = rc$menage,
		parcel = rc$Y02,
		name = rc$Y04B,
		province = rc$province,
		interview_date = paste0("20", rc$A11ANNEE, "-", formatC(rc$A11MOIS, width = 2, flag = "0"), "-", formatC(rc$A11JOUR, width = 2, flag = "0")),
		mixed = c(FALSE, TRUE)[match(rc$Y03, c("Pure", "Association de cultures"))],
		intercrop_fraction = rc$Y05 / 100,
		variety_type = ifelse(rc$Y06 == "Locales", "local", "improved"),
		finished = rc$Y07,
		left = rc$Y08 / 100,
		qty = rc$Y09A,
		unit = rc$Y09B,
		unit_kg = rc$Y09C,
		season_constraint = c("none", "drought", "excess water", "other", "animals", "disease", "other", "pests", "fire", "theft")[match(substr(rc$Y12, 1, 14), substr(c("none", "Sécheresse", "Détruit par la pluie", "Autre", "Détruit par des Animaux", "Maladie des plans (semis)", "Pas de main d'oeuvre", "Détruit par des Insectes", "Détruit par le feu", "Vols"), 1, 14))],
		sold_kg = rc$Y22A * rc$Y22C,
		sold_xof = rc$Y23
	)
	d$season_constraint[which(rc$Y10 == "Non")] <- "none"
	i <- match(d$name, crops$name)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$part[i]
	d$intercrop_fraction[which(d$intercrop_fraction <= 0 | d$intercrop_fraction > 1)] <- NA
	d$intercrop_fraction[which(!d$mixed & is.na(d$intercrop_fraction))] <- 1

	i <- match(d$unit, units$name)
	d$unit_kg[which(d$unit_kg < units$low[i] | d$unit_kg > units$high[i])] <- NA
	# harvest in kg: the weight of the unit must be 1
	d$unit_kg[which(d$unit == "Kilogramme" & d$unit_kg > 1)] <- NA
	d$unit_kg[which(d$unit == "Kilogramme" & d$unit_kg <= 1)] <- 1
	# no name of the unit: carts, etc.
	d$unit_kg[which(d$unit_kg <= 0 | (d$qty > 1 & d$unit_kg > 1000))] <- NA
	d$kg <- d$qty * d$unit_kg
	d$kg[which(d$kg <= 0)] <- NA
	d$expected_kg <- ifelse(d$finished == "Non" & d$left > 0 & d$left < 1, d$kg / (1 - d$left), NA)
	d$kg[which(d$finished == "Non")] <- NA
	d$crop_price <- d$sold_xof / d$sold_kg
	d$crop_price[which(d$crop_price < 20 | d$crop_price > 5000)] <- NA

	# the other crops on the plot
	pkey <- paste(d$cluster, d$household, d$parcel)
	pcrops <- tapply(d$crop, pkey, unique)
	d$intercrops <- "none"
	d$several <- FALSE
	for (i in which(d$mixed | pkey %in% pkey[duplicated(pkey)])) {
		oth <- setdiff(pcrops[[pkey[i]]], c(d$crop[i], NA))
		d$several[i] <- length(oth) > 0
		d$intercrops[i] <- ifelse(length(oth) > 0, paste(sort(oth), collapse = ";"), NA)
	}
	d$intercropped <- ifelse(is.na(d$mixed), d$several, d$mixed)
	d$intercrops[!d$intercropped] <- "none"
	# no crop identified
	d <- d[!is.na(d$crop), ]
	# two harvests of the same crop on a plot
	dkey <- paste(d$cluster, d$household, d$parcel, d$crop)
	d$kg[dkey %in% dkey[duplicated(dkey)]] <- NA
	d <- d[!duplicated(dkey), ]

### plots and inputs
	dp <- data.frame(
		cluster = rp$zd,
		household = rp$menage,
		field = rp$V00,
		parcel = rp$V02,
		farmer_ha = rp$V06,
		landscape_position = c("plain", "plateau", "valley", "slope")[match(rp$V10, c("Plaine", "Plateau", "Bas-fonds", "Versant"))],
		slope_class = ifelse(rp$V10 %in% c("Plaine", "Plateau"), "flat", NA),
		soil_texture = c("sand", "clay")[match(rp$V11, c("Sableux", "Argileux"))],
		land_tenure = c("owned", "used free of charge", "rented in", "shared rent", "pledge", "other")[match(rp$V14, c("Propriété", "Prêt gratuit", "Fermage", "Métayage", "Gage", "Autre"))],
		manure = c(TRUE, FALSE)[match(rp$V24, c("Oui", "Non"))],
		waste = c(TRUE, FALSE)[match(rp$V27, c("Oui", "Non"))],
		fertilizer_used = c(TRUE, FALSE)[match(rp$V29, c("Oui", "Non"))],
		N_splits = rp$V30,
		biocide_used = c(TRUE, FALSE)[match(rp$V32, c("Oui", "Non"))],
		insecticide_used = rp$V33AUNITE != "N'est pas utilisé",
		fungicide_used = rp$V33BUNITE != "N'est pas utilisé",
		herbicide_used = rp$V33CUNITE != "N'est pas utilisé",
		land_prep_traction = c("none", "manual", "animal", "tractor")[match(rp$V46, c("Sans labour", "Manuel", "Attelé", "Motorisé"))]
	)
	dp$OM_used <- dp$manure | dp$waste
	dp$OM_type <- ifelse(dp$manure & dp$waste, "farmyard manure;household waste", ifelse(dp$manure, "farmyard manure", ifelse(dp$waste, "household waste", "none")))
	i <- which(!dp$biocide_used)
	dp$insecticide_used[i] <- dp$fungicide_used[i] <- dp$herbicide_used[i] <- FALSE
	dp$N_splits[which(dp$N_splits == 9)] <- NA
	dp$N_splits[which(!dp$fertilizer_used)] <- 0
	dp$N_splits <- as.integer(dp$N_splits)
	dp$farmer_ha[which(dp$farmer_ha <= 0 | dp$farmer_ha >= 99)] <- NA

	# kg of urea, phosphate rock (Burkina phosphate), NPK, and DAP or other
	unit <- cbind(rp$V31AUNITE, rp$V31BUNITE, rp$V31CUNITE, rp$V31DUNITE)
	qty <- cbind(rp$V31AQUANTITE, rp$V31BQUANTITE, rp$V31CQUANTITE, rp$V31DQUANTITE)
	used <- unit != "N'est pas utilisé" & !(qty %in% "N'est pas utilisé")
	used[which(!dp$fertilizer_used), ] <- FALSE
	qty[!(used %in% TRUE)] <- NA
	kg <- matrix(as.numeric(qty) * c(1, 25, 50, 100)[match(unit, c("Kg", "Petit sac (25 kg)", "Sac moyen (50 kg)", "Gros sac (100 kg)"))], ncol = 4)
	kg[used %in% FALSE] <- 0
	dp$fert_kg <- rowSums(kg)
	products <- c("urea", "Phosphate rock", "NPK", "unknown")
	dp$fertilizer_type <- apply(used, 1, function(i) paste(products[which(i)], collapse = ";"))
	dp$fertilizer_type[which(dp$fertilizer_used & dp$fertilizer_type == "")] <- "unknown"
	dp$fertilizer_type[which(!dp$fertilizer_used)] <- "none"
	dp$fertilizer_type[is.na(dp$fertilizer_used)] <- NA
	# the composition of NPK, phosphate rock and 'DAP or other' is not known
	dp$N_kg <- kg[, 1] * 0.46 + ifelse(kg[, 3] == 0 & kg[, 4] == 0, 0, NA)
	dp$P_kg <- ifelse(kg[, 2] == 0 & kg[, 3] == 0 & kg[, 4] == 0, 0, NA)
	dp$K_kg <- ifelse(kg[, 3] == 0 & kg[, 4] == 0, 0, NA)
	key <- c("cluster", "household", "parcel")
	dp <- dp[!is.na(dp$parcel), setdiff(names(dp), c("manure", "waste"))]
	# three records of household 830-12 that were entered twice
	dp <- dp[!duplicated(dp[, key]), ]

	dg <- data.frame(
		cluster = rg$zd,
		household = rg$menage,
		parcel = rg$V02,
		gps_ha = rg$V22
	)
	# 99 and 99.99 are missing values
	dg$gps_ha[which(rg$V20 != "Oui" | dg$gps_ha <= 0 | dg$gps_ha >= 99)] <- NA

	d <- merge(d, dp, by = key, all.x = TRUE)
	d <- merge(d, dg, by = key, all.x = TRUE)

### areas and values per ha
	d$field_size <- ifelse(is.na(d$gps_ha), d$farmer_ha, d$gps_ha)
	area <- d$field_size * d$intercrop_fraction
	# no values per ha for areas smaller than 0.005 ha (50 m2)
	area[which(area < 0.005)] <- NA
	field_ha <- d$field_size
	field_ha[which(field_ha < 0.005)] <- NA

	d$yield <- d$kg / area
	d$expected_yield <- d$expected_kg / area
	high <- ifelse(d$yield_part %in% c("grain", "seed", "flowers", "bolls") | (d$yield_part %in% "leaves" & d$crop != "cabbage"), 10000, 100000)
	d$yield[which(d$yield > high | d$yield < 1)] <- NA
	d$expected_yield[which(d$expected_yield > high | d$expected_yield < 1)] <- NA
	d$yield_isfresh <- TRUE
	d$crop_cut <- FALSE

	d$fertilizer_amount <- d$fert_kg / field_ha
	d$N_fertilizer <- d$N_kg / field_ha
	d$P_fertilizer <- d$P_kg / field_ha
	d$K_fertilizer <- d$K_kg / field_ha
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- NA
	i <- which(!d$fertilizer_used)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- 0

### location
	# centroid of the province (GADM 4.1), with the distance to its boundary as uncertainty
	geo <- data.frame(
		province = c(
			"BALE", "BANWA", "KOSSI", "MOUHOUN", "NAYALA", "SOUROU", "COMOE", "LERABA", "KADIOGO", "BOULGOU",
			"KOULPELGO", "KOURITENGA", "BAM", "NAMENTENGA", "SANMATENGA", "BOULKIEMDE", "SANGUIE", "SISSILI", "ZIRO", "BAZEGA",
			"NAHOURI", "ZOUNDWEOGO", "GNAGNA", "GOURMA", "KOMANDJOARI", "KOMPIENGA", "TAPOA", "HOUET", "KENEDOUGOU", "TUY",
			"LOROUM", "PASSORE", "YATENGA", "ZONDOMA", "GANZOURGOU", "KOURWEOGO", "OUBRITENGA", "OUDALAN", "SENO", "SOUM",
			"YAGHA", "BOUGOURIBA", "IOBA", "NOUMBIEL", "PONI"
		),
		adm1 = c(
			"Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Cascades", "Cascades", "Centre", "Centre-Est",
			"Centre-Est", "Centre-Est", "Centre-Nord", "Centre-Nord", "Centre-Nord", "Centre-Ouest", "Centre-Ouest", "Centre-Ouest", "Centre-Ouest", "Centre-Sud",
			"Centre-Sud", "Centre-Sud", "Est", "Est", "Est", "Est", "Est", "Haut-Bassins", "Haut-Bassins", "Haut-Bassins",
			"Nord", "Nord", "Nord", "Nord", "Plateau-Central", "Plateau-Central", "Plateau-Central", "Sahel", "Sahel", "Sahel",
			"Sahel", "Sud-Ouest", "Sud-Ouest", "Sud-Ouest", "Sud-Ouest"
		),
		adm2 = c(
			"Balé", "Banwa", "Kossi", "Mouhoun", "Nayala", "Sourou", "Comoé", "Léraba", "Kadiogo", "Boulgou",
			"Koulpélogo", "Kouritenga", "Bam", "Namentenga", "Sanmatenga", "Boulkiemdé", "Sanguié", "Sissili", "Ziro", "Bazèga",
			"Nahouri", "Zoundwéogo", "Gnagna", "Gourma", "Komandjoari", "Kompienga", "Tapoa", "Houet", "Kénédougou", "Tuy",
			"Loroum", "Passoré", "Yatenga", "Zondoma", "Ganzourgou", "Kourwéogo", "Oubritenga", "Oudalan", "Séno", "Soum",
			"Yagha", "Bougouriba", "Ioba", "Noumbiel", "Poni"
		),
		longitude = c(
			-3.0734, -4.1711, -3.8808, -3.417, -3.0243, -3.016, -4.4301, -5.2668, -1.5023, -0.4495,
			0.2019, -0.3157, -1.5862, -0.5087, -1.0304, -2.1458, -2.6138, -2.2303, -1.889, -1.4526,
			-1.2084, -0.9792, 0.0195, 0.629, 0.7306, 0.8861, 1.7404, -4.2554, -4.9787, -3.5188,
			-2.1704, -2.1692, -2.3848, -2.3758, -0.7738, -1.8127, -1.3072, -0.3323, -0.0322, -1.2885,
			0.6015, -3.3821, -2.9691, -2.9557, -3.3576
		),
		latitude = c(
			11.7222, 12.254, 12.9242, 12.2008, 12.6965, 13.2495, 10.2982, 10.6174, 12.3225, 11.512,
			11.4163, 12.1932, 13.4703, 13.1807, 13.2422, 12.3158, 12.2122, 11.3122, 11.6346, 11.9606,
			11.2059, 11.5716, 12.944, 12.1432, 12.7484, 11.4335, 12.0701, 11.2917, 11.424, 11.4395,
			13.9381, 12.9005, 13.6032, 13.1952, 12.2526, 12.6257, 12.6394, 14.653, 13.9479, 14.2368,
			13.4042, 10.899, 11.0736, 9.8733, 10.3028
		),
		geo_uncertainty = c(
			69880, 71547, 64764, 69309, 45457, 68337, 98782, 51014, 49716, 69082,
			51778, 51599, 53763, 92250, 86127, 49990, 70013, 93761, 63970, 65421,
			62091, 50130, 77790, 96345, 64541, 69234, 97111, 97296, 74047, 75521,
			57749, 69331, 86336, 41332, 50751, 44942, 54011, 79188, 65143, 88744,
			74033, 48831, 40716, 56340, 76171
		)
	)
	i <- match(d$province, geo$province)
	d$adm1 <- geo$adm1[i]
	d$adm2 <- geo$adm2[i]
	d$longitude <- geo$longitude[i]
	d$latitude <- geo$latitude[i]
	d$geo_uncertainty <- geo$geo_uncertainty[i]
	d$geo_source <- "GADM 4.1, adm2"
	d$geo_from_source <- FALSE

	d$hhid <- paste(d$cluster, d$household, sep = "_")
	d$plot_id <- as.character(d$parcel)
	d$field_id <- as.character(d$field)
	d$trial_id <- "1"
	d$country <- "Burkina Faso"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2014L
	d$currency <- "XOF"

	d <- d[, setdiff(names(d), c("cluster", "household", "parcel", "field", "name", "province", "mixed", "several", "finished", "left", "qty", "unit", "unit_kg", "kg", "expected_kg", "sold_kg", "sold_xof", "farmer_ha", "gps_ha", "fert_kg", "N_kg", "P_kg", "K_kg"))]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Mali: Enquête Agricole de Conjoncture Intégrée aux Conditions de Vie des Ménages 2017

The EAC-I 2017 is a multi-topic survey of farm households in Mali, on the links between agriculture and household welfare. Each household was visited twice: a first visit between August and October 2017, at planting, and a second visit from November 2017 to February 2018, at harvest. Plot areas were measured with GPS. The survey has data on plots, crops, inputs (fertilizer, pesticides, seed), irrigation, labour, production and its use, livestock and household characteristics.
"

issues <- "
	The harvest is reported in different states (s7fq13b): ears or panicles (5,234 records), shelled or hulled (9,035), not shelled or hulled (7,237) and threshed (12). The weight of ears or panicles is not the weight of grain, and there is no conversion factor, so yield is NA for these records. 'Not shelled or hulled' is kept: it is the normal way to report rice (paddy) and groundnut (in shell), but for other cereals it may overstate grain yield.
	Harvests of 0 kg (3) were set to NA. Yields above 10,000 kg/ha were set to NA (373 records); N rates above 200 kg/ha were set to NA with the P and K rates (298 records). These two limits were in the original script. Fertilizer amounts above 1,000 kg/ha (345 records, up to 2.9 million kg/ha) and seed rates of grain and seed crops above 1,000 kg/ha (38 records) were also set to NA.
	The 12 crop records with a crop code that is not in the questionnaire were removed.
	For the 17 crop records on plots smaller than 0.01 ha, yield and the other values per ha are NA.
	If the harvest was not finished (72 records), yield is NA and expected_yield is the amount harvested divided by the share of the area that was harvested.
	Fertilizer is reported for the plot. The rates are the plot total divided by the plot area and are given to all crops on the plot. N, P and K are only computed if no NPK and no 'other' fertilizer was used, because their composition is not known (urea: 46% N; DAP: 18% N and 20% P). The unit codes of the fertilizer amounts (1 = kg, 2 = ton, 3 = bag of 50 kg, 4 = other) were taken from the original script and could not be checked.
	The codes for the reasons of crop loss (s7fq07) 2 to 5 could not be checked; the labels in the online data dictionary are cut off. They were kept as in the original script.
	The coordinates are those of the cluster (enumeration area), which were displaced by the data providers to protect privacy.
"

notes <- "
	One record for each household, plot and crop (first visit: eaci17_s11cp1.csv), joined with the plot (eaci17_s11bp1.csv) and its inputs (second visit: eaci17_s07dp2.csv) by cluster, household, block and plot, and with the production (eaci17_s7fp2.csv) by the same key and the crop.
	field_size is the GPS measured area of the plot times the share of the plot with the crop.
	Missing values are coded as 'Inf' in the csv files.
	Planting dates are in 2017. Harvest dates use the reported year (2017 or 2018).
	irrigated is TRUE for full water control, controlled submersion and developed lowlands (s11bq36 codes 21 to 23), and FALSE for rainfed crops, flood recession, undeveloped lowlands and free submersion.
	Not processed: organic matter amounts, compost and other organic inputs (their unit codes are not known), pesticide amounts, seed cost, land tenure (labels cut off in the data dictionary), relief and soil type, erosion control, expected production at the first visit, crop losses, drying and threshing, use of the production, labour, input costs, livestock, and the household modules.
"

	uri <- "doi:10.48529/0v50-h966"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol="LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		carob_contributor = "Robert Hijmans",
		carob_date = "2025-05-14",
		carob_effort = NA,
		data_organization = "MAM;WB",
		data_citation = "Cellule de Planification et de Statistiques, Institut National de la Statistique & Direction Nationale de l'Agriculture (2019). Enquête Agricole de Conjoncture Intégrée aux Conditions de Vie des Ménages 2017. World Bank. https://doi.org/10.48529/0V50-H966",		
		carob_completion = 5,
		carob_LLM = "Claude Opus 5.6",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield"
	)

	crop_codes <- data.frame(
		code = c(101, 102, 103, 104, 105, 106, 107, 110, 111, 112, 113, 120, 121, 122, 123, 124, 130, 131, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 221, 222, 301, 302, 303, 304, 305, 306, 307, 308, 309, 310, 311, 312, 313, 314, 315, 316, 401, 402, 403, 501, 502, 503, 504, 601, 602, 603, 701, 702, 703), 
		name = c("millet", "sorghum", "rice", "maize", "wheat", "barley", "white fonio", "sweetpotato", "yam", "cassava", "taro", "black eyed peas", "peanut", "voandzou", "soybean", "sesame", "sweet peas", "ginger", "tomato", "onion", "shallot", "garlic", "pepper", "anise-caraway", "carrot", "okra", "lettuce", "potato", "eggplant", "cucumber", "watermelon", "melon", "squash and zucchini", "green sorel", "red sorrel of guinea", "cabbages other food-crop productions", "mint", "beetroot", "green beas", "bell pepper", "orange", "soft banana", "plantain banana", "mango timber species", "papaya", "grapefruit", "mandarin", "guava", "lemon forage crops", "date", "cashew", "mexican lime", "custard apple non-classified crops", "graft lote", "oil palm", "tangerine", "cotton", "tobacco", "dah/fiber", "eucalyptus", "cacia", "gmelina tubers", "neem", "cowpea", "forage black eyed peas", "bourgou legumes", "sisal", "henna", "calabash")
	)
	crop_codes$name <- carobiner::replace_values(crop_codes$name,
		c("green sorel", "red sorrel of guinea", "dah/fiber", "sweet peas", "black eyed peas", "calabash", "peanut", "voandzou", "cabbages other food-crop productions", "squash and zucchini"),
		c("sorrel", "roselle", "roselle", "pea", "cowpea", "bottle gourd", "groundnut", "bambara groundnut", "cabbage", "squash")
	)

	dgeo <- read.csv(ff[basename(ff) == "eaci_geovariables_2017.csv"])
	geo <- data.frame(
		cluster = dgeo$grappe,
		longitude = dgeo$lon_dd_mod,
		latitude = dgeo$lat_dd_mod
	)

	s11bp1 <- read.csv(ff[basename(ff) == "eaci17_s11bp1.csv"])
	s11cp1 <- read.csv(ff[basename(ff) == "eaci17_s11cp1.csv"])
	s7dp2 <- read.csv(ff[basename(ff) == "eaci17_s07dp2.csv"])
	s7fp2 <- read.csv(ff[basename(ff) == "eaci17_s7fp2.csv"])
	# missing values are "Inf"
	for (v in names(s11bp1)) s11bp1[[v]][!is.finite(s11bp1[[v]])] <- NA
	for (v in names(s11cp1)) s11cp1[[v]][!is.finite(s11cp1[[v]])] <- NA
	for (v in names(s7dp2)) s7dp2[[v]][!is.finite(s7dp2[[v]])] <- NA
	for (v in names(s7fp2)) s7fp2[[v]][!is.finite(s7fp2[[v]])] <- NA

### plots
	plot <- data.frame(
		cluster = s11bp1$grappe,
		household = s11bp1$exploitation,
		block = s11bp1$s11bq01,
		parcel = s11bp1$s11bq02,
		plot_ha = s11bp1$s11bq07,
		irrigated = s11bp1$s11bq36 %in% 21:23,
		# 1: none; 2: manual; 3: animal; 4: manual and animal; 5: motorized; 6: manual and motorized; 7: animal and motorized
		land_prep_traction = c("none", "manual", "animal", "manual;animal", "tractor", "manual;tractor", "animal;tractor")[s11bp1$s11bq44]
	)
	plot$irrigated[is.na(s11bp1$s11bq36) | s11bp1$s11bq36 < 10] <- NA

### crops
	d <- data.frame(
		cluster = s11cp1$grappe,
		household = s11cp1$exploitation,
		block = s11cp1$s11cq01,
		parcel = s11cp1$s11cq02,
		crop_code = s11cp1$s11cq03,
		crop_fraction = s11cp1$s11cq07 / 100,
		variety = c("BG 90-2", "Gambiaka", "Gambiaka Suruni", "Adny11", "Nerica", NA)[s11cp1$s11cq09],
		variety_type = c("local", "improved", "improved", "improved", "improved")[s11cp1$s11cq10],
		# 1: gram; 2: kg
		seed_kg = s11cp1$s11cq11a * c(0.001, 1)[s11cp1$s11cq11b],
		planting_date = paste0("2017-", formatC(s11cp1$s11cq14b, width=2, flag="0"), "-", formatC(s11cp1$s11cq14a, width=2, flag="0"))
	)
	d$planting_date[is.na(s11cp1$s11cq14b) | is.na(s11cp1$s11cq14a)] <- NA
	# a few impossible dates (e.g. 31 June)
	d$planting_date[is.na(as.Date(d$planting_date, optional=TRUE))] <- NA
	d <- d[!is.na(d$crop_code), ]

### inputs
	inp <- data.frame(
		cluster = s7dp2$grappe,
		household = s7dp2$exploitation,
		block = s7dp2$s7dq01,
		parcel = s7dp2$s7dq02,
		OM_used = s7dp2$s7dq05 == 1 | (s7dp2$s7dq10 == 1 & !is.na(s7dp2$s7dq10)) | (s7dp2$s7dq16 == 1 & !is.na(s7dp2$s7dq16)),
		fertilizer_used = s7dp2$s7dq22 == 1,
		N_splits = as.integer(s7dp2$s7dq24),
		biocide_used = s7dp2$s7dq27 == 1,
		herbicide_used = s7dp2$s7dq30c1 > 0
	)
	inp$N_splits[which(inp$N_splits > 3)] <- NA
	inp$herbicide_used[is.na(inp$herbicide_used) & !is.na(inp$biocide_used)] <- FALSE
	fert_month <- s7dp2$s7dq23b
	fert_year <- ifelse(fert_month < 4, 2018, 2017)
	inp$fertilizer_date <- paste0(fert_year, "-", formatC(fert_month, width=2, flag="0"), "-", formatC(s7dp2$s7dq23a, width=2, flag="0"))
	inp$fertilizer_date[is.na(fert_month) | is.na(s7dp2$s7dq23a)] <- NA
	inp$fertilizer_date[is.na(as.Date(inp$fertilizer_date, optional=TRUE))] <- NA

	# amounts (kg) of urea, DAP, NPK and other fertilizer. Units: 1=Kilogram 2=Ton 3=Bag 4=Other
	ukg <- c(1, 1000, 50, NA)
	famnt <- cbind(
		urea = s7dp2$s7dq26a1 * ukg[s7dp2$s7dq26a2],
		DAP = s7dp2$s7dq26b1 * ukg[s7dp2$s7dq26b2],
		NPK = s7dp2$s7dq26c1 * ukg[s7dp2$s7dq26c2],
		unknown = s7dp2$s7dq26d1 * ukg[s7dp2$s7dq26d2]
	)
	fq <- cbind(s7dp2$s7dq26a1, s7dp2$s7dq26b1, s7dp2$s7dq26c1, s7dp2$s7dq26d1)
	# not used
	famnt[is.na(fq) | fq == 0] <- 0
	inp$fert_kg <- rowSums(famnt)
	ftype <- rep("", nrow(inp))
	for (i in 1:4) {
		j <- which(famnt[,i] > 0 | is.na(famnt[,i]))
		ftype[j] <- paste(ftype[j], colnames(famnt)[i], sep=";")
	}
	inp$fertilizer_type <- gsub("^;", "", ftype)
	inp$fertilizer_type[inp$fertilizer_type == ""] <- "none"
	inp$N_kg <- famnt[,1] * 0.46 + famnt[,2] * 0.18
	inp$P_kg <- famnt[,2] * 0.20
	inp$K_kg <- 0
	i <- which(is.na(famnt[,3]) | famnt[,3] > 0 | is.na(famnt[,4]) | famnt[,4] > 0)
	inp$N_kg[i] <- inp$P_kg[i] <- inp$K_kg[i] <- NA
	i <- which(is.na(inp$fertilizer_used))
	inp$fert_kg[i] <- inp$N_kg[i] <- inp$P_kg[i] <- inp$K_kg[i] <- inp$fertilizer_type[i] <- NA

### production
	prod <- data.frame(
		cluster = s7fp2$grappe,
		household = s7fp2$exploitation,
		block = s7fp2$s7fq01,
		parcel = s7fp2$s7fq02,
		crop_code = s7fp2$s7fq03,
		season_constraint = c("drought", "excess water", "fire", "wild animals", "pests", "disease", "theft", NA, NA)[s7fp2$s7fq07],
		state = s7fp2$s7fq13b,
		finished = s7fp2$s7fq10 == 1,
		left = s7fp2$s7fq11 / 100,
		prodkg = s7fp2$s7fq13a * s7fp2$s7fq13d
	)
	prod$season_constraint[which(s7fp2$s7fq06 == 2)] <- "none"
	# the year is not always given; January to March is in 2018
	hy <- s7fp2$s7fq05c
	hy[is.na(hy)] <- ifelse(s7fp2$s7fq05b[is.na(hy)] < 4, 2018, 2017)
	h1 <- as.Date(paste0(hy, "-", s7fp2$s7fq05b, "-", s7fp2$s7fq05a), optional=TRUE)
	hy <- s7fp2$s7fq12c
	hy[is.na(hy)] <- ifelse(s7fp2$s7fq12b[is.na(hy)] < 4, 2018, 2017)
	h2 <- as.Date(paste0(hy, "-", s7fp2$s7fq12b, "-", s7fp2$s7fq12a), optional=TRUE)
	# the middle of the harvest period, unless that period is longer than 60 days
	hd <- as.Date(rowMeans(cbind(h1, h2), na.rm=TRUE))
	hd[which(abs(h2 - h1) > 60)] <- NA
	prod$harvest_date <- as.character(hd)
	prod$harvest_date[is.na(hd)] <- NA

	d <- merge(d, plot, by=c("cluster", "household", "block", "parcel"), all.x=TRUE)
	d <- merge(d, inp, by=c("cluster", "household", "block", "parcel"), all.x=TRUE)
	d <- merge(d, prod, by=c("cluster", "household", "block", "parcel", "crop_code"), all.x=TRUE)
	d <- merge(d, geo, by="cluster", all.x=TRUE)

	d$crop <- crop_codes$name[match(d$crop_code, crop_codes$code)]
	# forage cowpea
	d$crop[d$crop == "forage black eyed peas"] <- "cowpea"
	# crop codes that are not in the questionnaire
	d <- d[!is.na(d$crop), ]

	# intercrops: the other crops on the plot
	pk <- paste(d$cluster, d$household, d$block, d$parcel)
	crops <- tapply(d$crop, pk, function(x) x)
	d$intercrops <- "none"
	for (i in which(pk %in% pk[duplicated(pk)])) {
		oth <- na.omit(unique(crops[[pk[i]]]))
		oth <- oth[oth != d$crop[i]]
		if (length(oth) > 0) d$intercrops[i] <- paste(sort(oth), collapse=";")
	}

	d$hhid <- paste0(d$cluster, formatC(d$household, width=2, flag="0"))
	d$plot_id <- paste(d$block, d$parcel, sep="-")

	d$field_size <- d$plot_ha * d$crop_fraction
	d$field_size[which(d$field_size == 0)] <- NA
	# per ha values are not computed for very small plots
	area <- d$field_size
	area[which(d$plot_ha < 0.01)] <- NA
	plot_ha <- d$plot_ha
	plot_ha[which(plot_ha < 0.01)] <- NA

	# ears or panicles are not grain
	d$prodkg[which(d$state == 1)] <- NA
	d$prodkg[which(d$prodkg == 0)] <- NA
	yield <- d$prodkg / area
	yield[which(yield > 10000)] <- NA
	d$yield <- ifelse(d$finished, yield, NA)
	d$expected_yield <- ifelse(d$finished, NA, yield / (1 - d$left))
	d$expected_yield[!is.finite(d$expected_yield)] <- NA
	d$seed_rate <- d$seed_kg / area

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("millet", "sorghum", "rice", "maize", "wheat", "barley", "white fonio", "fonio")] <- "grain"
	d$yield_part[d$crop %in% c("cowpea", "groundnut", "bambara groundnut", "soybean", "sesame", "pea")] <- "seed"
	d$yield_part[d$crop %in% c("sweetpotato", "cassava", "taro")] <- "roots"
	d$yield_part[d$crop %in% c("yam", "potato")] <- "tubers"
	d$yield_part[d$crop == "cotton"] <- "bolls"

	d$fertilizer_amount <- d$fert_kg / plot_ha
	d$N_fertilizer <- d$N_kg / plot_ha
	d$P_fertilizer <- d$P_kg / plot_ha
	d$K_fertilizer <- d$K_kg / plot_ha
	i <- which(d$N_fertilizer > 200)
	d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- NA
	# clear errors (up to 2.9 million kg/ha)
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- NA
	i <- which(d$seed_rate > 1000 & d$yield_part %in% c("grain", "seed"))
	d$seed_rate[i] <- NA

	d$cluster <- d$household <- d$block <- d$parcel <- d$crop_code <- d$crop_fraction <- NULL
	d$plot_ha <- d$seed_kg <- d$fert_kg <- d$N_kg <- d$P_kg <- d$K_kg <- d$state <- d$finished <- d$left <- d$prodkg <- NULL

	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$country <- "Mali"
	d$currency <- "XOF"
	d$survey_year <- 2017L
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000
	d$crop_cut <- FALSE
	d$yield_isfresh <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

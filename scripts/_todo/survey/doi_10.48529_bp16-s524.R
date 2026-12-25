# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fertilizer_type: mixed

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
National Survey on Household Living Conditions and Agriculture 2011

The ECVM/A is an integrated multi-topic household survey done for the purpose of evaluating poverty and living conditions in Niger.

The main objectives of the ECVMA are to:
- Gauge the progress made with achievement of the Millennium Development Goals (MDGs);
- Facilitate the updating of the social indicators used in formulating the policies aimed at improving the living conditions of the population;
- Provide data related to several areas that are important to Niger without conducting specific surveys on individual topics ;
- Provide data on several important areas for Niger that are not necessarily collected in other more specific surveys.

The ECVM/A involves two visits, which means that each household is visited twice. The first visit takes place during the planting season. The second visit takes place during the harvest season. The household and agriculture/livestock, as well as the community/price questionnaire are administered during the first visit. During the second visit, only the household and agriculture/livestock questionnaires are administered.
"

issues <- "
	2011 was a drought year. Yield is 0 for 3,067 crops that were reported as 100% lost (see season_constraint).
	No yield for other harvests that are 0 or missing.
	No yield if the kg per unit is not plausible (167 harvests), e.g. a 100 kg sack of 2 kg.
	No yield for bunches of cowpea, groundnut and other pulses (25); they are not threshed.
	No yield for several pure crops on one plot without their own area (112 records).
	No yield if a crop has two different harvests on a plot (38 cases).
	Yields set to NA: 25 that are too high and 70 below 1 kg/ha (limits in the notes).
	Many yields are very low (1,199 of 1 to 10 kg/ha), mostly of mixed cowpea and sorghum.
	The amount of fertilizer is not known for 600 of 1,705 records, e.g. the weight of a tiya is not given.
	The part of roselle that was harvested is not known (leaves, calyces or seeds).
	The code 'insects, birds' for the cause of losses is stored as pests.
	The survey coordinates are in whole degrees; 20 of the 270 clusters are outside Niger.
	The date of harvest is not reported.
"

notes <- "
	One record for each crop on each plot (parcel of a field) in the rainy season of 2011.
	Crops, areas and inputs are from the first visit; harvests are from the second visit.
	field_size is the plot: GPS area (second visit, else first), else the farmer's estimate (3,212 records).
	Yield is the harvest divided by the area planted with the crop (field_size times intercrop_fraction).
	Mixed crops usually have the area of the whole plot; intercrop_fraction is then 1 for each crop.
	The kg of a harvest are from the survey, not from a conversion in this script.
	The price of millet sold in bunches and in grain measures is the same per kg.
	The kg of bunches of millet and sorghum was therefore taken as grain.
	Values per ha are NA if the crop area is below 0.005 ha or below 5% of the plot.
	Highest yields: 10,000 kg/ha for grain, seed, leaves (not cabbage) and cotton, 100,000 for others.
	Fertilizer is for the plot, divided by the plot area. NPK is 15-15-15.
	N, P and K are NA if mixed fertilizer was used or if an amount is not known.
	irrigated is TRUE if a river, well, borehole or dam was the main source of water in the rainy season.
	Departments are matched to GADM 4.1. Abalak and Niamey use the region.
	Coordinates are the department centroid, or the survey coordinates if these are more precise.
	Oseille is roselle, jaxatu is african eggplant, souchet is tiger nut.
	intercrop_fraction is below 0.95 for 2,243 records with a smaller crop area. Areas that miss a digit were set to the plot.
	The fixed width text files were read with the positions in the SAS syntax files.
	Names of 'other' crops were used where they are clear (e.g. malahya is jute mallow); the others were removed.
	NOT PROCESSED: seed amounts, amounts of pesticides and manure, use of the harvest.
	NOT PROCESSED: off-season crops, tree crops, labor, livestock and household sections.
"

	uri <- "doi:10.48529/bp16-s524"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0,
		data_citation = "Survey and Census Division, National Institute of Statistics. National Survey on Household Living Conditions and Agriculture 2011. World Bank. https://doi.org/10.48529/bp16-s524"
	)

	# fixed width files; see the SAS syntax files for the positions of the variables
	rhh <- readLines(ff[basename(ff) == "ecvmasection00_p1_en.dat"], encoding = "latin1", warn = FALSE)
	rgv <- readLines(ff[basename(ff) == "NER_HouseholdGeovars_Y1.dat"], warn = FALSE)
	rea <- readLines(ff[basename(ff) == "NER_EA_Offsets.dat"], warn = FALSE)
	rp1 <- iconv(readLines(ff[basename(ff) == "ecvmaas1_p1_en.dat"], warn = FALSE), "latin1", "UTF-8")
	rp2 <- iconv(readLines(ff[basename(ff) == "ecvmaas1_p2_en.dat"], warn = FALSE), "latin1", "UTF-8")
	rcr <- iconv(readLines(ff[basename(ff) == "ecvmaas2b_p1_en.dat"], warn = FALSE), "latin1", "UTF-8")
	rha <- iconv(readLines(ff[basename(ff) == "ecvmaas2e_p2_en.dat"], warn = FALSE), "latin1", "UTF-8")

	crops <- data.frame(
		code = 1:47,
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
	# names given for "other" crops (code 48)
	others <- data.frame(
		name = c(
			"canne", "canne a sucre", "canna a sucre", "canne asucre", "courgette", "courgett", "malahiya", "malahya",
			"malohia", "malohiya", "malohya", "molohiya", "maloyi", "molohia", "morinfa", "moringa", "morengua",
			"mouga", "mounga", "salade", "mil", "tabac", "manguier", "citronier", "dattier", "dattiers"
		),
		crop = c(
			"sugarcane", "sugarcane", "sugarcane", "sugarcane", "zucchini", "zucchini", "jute mallow", "jute mallow",
			"jute mallow", "jute mallow", "jute mallow", "jute mallow", "jute mallow", "jute mallow", "moringa", "moringa", "moringa",
			"moringa", "moringa", "lettuce", "pearl millet", "tobacco", "mango", "lemon", "date", "date"
		),
		part = c(
			"stems", "stems", "stems", "stems", "fruit", "fruit", "leaves", "leaves",
			"leaves", "leaves", "leaves", "leaves", "leaves", "leaves", "leaves", "leaves", "leaves",
			"leaves", "leaves", "leaves", "grain", "leaves", "fruit", "fruit", "fruit", "fruit"
		)
	)

	# plausible weight (kg) of one local unit
	units <- data.frame(
		# kg, gram, bunch, tiya, tongolo, 50 kg sack, 100 kg sack, basket
		code = c(1, 2, 4, 5, 6, 7, 8, 9),
		low = c(1, 0.001, 1, 1, 1, 10, 20, 5),
		high = c(1, 0.001, 40, 6, 50, 100, 150, 60)
	)

### crops on the plots (first visit)
	d <- data.frame(
		cluster = as.numeric(substr(rcr, 7, 9)),
		household = as.numeric(substr(rcr, 10, 11)),
		field = as.numeric(substr(rcr, 16, 17)),
		parcel = as.numeric(substr(rcr, 43, 43)),
		code = as.numeric(substr(rcr, 59, 60)),
		other = tolower(trimws(substr(rcr, 45, 58))),
		mixed = as.numeric(substr(rcr, 61, 61)),
		crop_m2 = as.numeric(substr(rcr, 62, 67)),
		seed = as.numeric(substr(rcr, 68, 68)),
		month = as.numeric(substr(rcr, 70, 70))
	)
	d <- d[!is.na(d$code), ]
	d$mixed <- c(FALSE, TRUE)[ifelse(d$mixed %in% 1:2, d$mixed, NA)]
	d$variety_type <- c("local", NA, "improved", NA)[ifelse(d$seed %in% 1:4, d$seed, NA)]
	d$planting_date <- c("2011-03", "2011-04", "2011-05", "2011-06", "2011-07", "2011-08")[match(d$month, 3:8)]
	key <- c("cluster", "household", "field", "parcel")
	# the same crop twice on a plot
	d <- d[!duplicated(d[, c(key, "code")]), setdiff(names(d), c("seed", "month"))]

### harvest (second visit)
	dh <- data.frame(
		cluster = as.numeric(substr(rha, 7, 9)),
		household = as.numeric(substr(rha, 10, 11)),
		field = as.numeric(substr(rha, 16, 17)),
		parcel = as.numeric(substr(rha, 42, 42)),
		code = as.numeric(substr(rha, 58, 59)),
		other_h = tolower(trimws(substr(rha, 44, 57))),
		qty = as.numeric(substr(rha, 60, 65)),
		unit = as.numeric(substr(rha, 66, 67)),
		kg = as.numeric(substr(rha, 68, 73)),
		loss = as.numeric(substr(rha, 74, 74)),
		percent = as.numeric(substr(rha, 75, 77)),
		cause = as.numeric(substr(rha, 78, 78)),
		sold_kg = as.numeric(substr(rha, 88, 92)),
		sold_xof = as.numeric(substr(rha, 93, 99))
	)
	dh <- dh[!is.na(dh$code), ]
	# nothing harvested and reported as 100% lost
	dh$lost <- dh$loss %in% 1 & dh$percent %in% 100 & (is.na(dh$kg) | dh$kg == 0)
	# missing values
	dh$kg[which(dh$kg <= 0 | dh$kg %in% c(9999, 99999, 999999))] <- NA
	dh$qty[which(dh$qty <= 0 | dh$qty >= 9999)] <- NA
	dh$kg_unit <- dh$kg / dh$qty
	i <- match(dh$unit, units$code)
	dh$kg[which(dh$kg_unit < 0.99 * units$low[i] | dh$kg_unit > 1.01 * units$high[i])] <- NA
	# bunches of cowpea, groundnut, etc. are not threshed
	dh$kg[which(dh$unit == 4 & !(dh$code %in% 1:2))] <- NA
	dh$season_constraint <- c("pests", "disease", "drought", "flood", "theft", "animals", "other", "other")[ifelse(dh$cause %in% 1:8, dh$cause, NA)]
	dh$season_constraint[which(dh$loss == 2)] <- "none"
	dh$crop_price <- dh$sold_xof / dh$sold_kg
	dh$crop_price[which(dh$sold_kg <= 0 | dh$sold_kg %in% c(9999, 99999) | dh$sold_xof %in% c(9999, 99999, 999999, 9999999))] <- NA
	dh$crop_price[which(dh$crop_price < 20 | dh$crop_price > 5000)] <- NA
	# two different harvests of the same crop on a plot
	dkey <- do.call(paste, dh[, c(key, "code")])
	i <- dkey %in% dkey[duplicated(dkey)]
	dh$kg[i] <- NA
	dh$lost[i] <- FALSE
	dh$harvested <- TRUE
	dh <- dh[!duplicated(dkey), c(key, "code", "harvested", "lost", "other_h", "kg", "season_constraint", "crop_price")]

### plots
	dp <- data.frame(
		cluster = as.numeric(substr(rp1, 7, 9)),
		household = as.numeric(substr(rp1, 10, 11)),
		field = as.numeric(substr(rp1, 16, 17)),
		parcel = as.numeric(substr(rp1, 43, 43)),
		farmer_m2 = as.numeric(substr(rp1, 44, 49)),
		gps1 = as.numeric(substr(rp1, 50, 55)),
		field_distance = as.numeric(substr(rp1, 56, 58))
	)
	tenure <- as.numeric(substr(rp1, 67, 67))
	soil <- as.numeric(substr(rp1, 93, 93))
	topo <- as.numeric(substr(rp1, 94, 94))
	water <- as.numeric(substr(rp1, 143, 143))
	dp$land_tenure <- c("owned", "rented in", "pledge", "used free of charge", "other")[ifelse(tenure %in% 1:5, tenure, NA)]
	dp$soil_texture <- c("sand", "silt", "clay")[ifelse(soil %in% 1:3, soil, NA)]
	dp$landscape_position <- c("hill", "plain", "slope", "slope", "valley")[ifelse(topo %in% 1:5, topo, NA)]
	dp$slope_class <- c(NA, "flat", "gentle slope", "steep slope", NA)[ifelse(topo %in% 1:5, topo, NA)]
	dp$irrigation_source <- c("river", "groundwater", "groundwater", "dam", "none", "unknown")[ifelse(water %in% 1:6, water, NA)]
	dp$irrigated <- dp$irrigation_source != "none"
	dp$field_distance[which(dp$field_distance >= 99)] <- NA
	# areas are in m2; 0, 999 and 999999 are missing values
	for (v in c("farmer_m2", "gps1")) dp[[v]][which(dp[[v]] <= 0 | dp[[v]] %in% c(999, 9999, 99999) | dp[[v]] >= 999998)] <- NA

	dp2 <- data.frame(
		cluster = as.numeric(substr(rp2, 7, 9)),
		household = as.numeric(substr(rp2, 10, 11)),
		field = as.numeric(substr(rp2, 16, 17)),
		parcel = as.numeric(substr(rp2, 43, 43)),
		gps2 = as.numeric(substr(rp2, 44, 49))
	)
	dp2$gps2[which(dp2$gps2 <= 0 | dp2$gps2 %in% c(999, 9999, 99999) | dp2$gps2 >= 999998)] <- NA
	dp2 <- dp2[!is.na(dp2$gps2) & !is.na(dp2$field), ]
	dp2 <- dp2[!duplicated(dp2[, key]), ]

### inputs
	di <- dp[, key]
	om <- as.numeric(substr(rp1, 167, 167))
	residue <- as.numeric(substr(rp1, 178, 178))
	di$OM_used <- c(TRUE, FALSE)[ifelse(om %in% 1:2, om, NA)]
	di$manure <- di$OM_used & as.numeric(substr(rp1, 168, 168)) %in% 1:5
	di$compost <- di$OM_used & as.numeric(substr(rp1, 174, 174)) %in% 1:3
	di$OM_type <- ifelse(di$manure & di$compost, "farmyard manure;compost", ifelse(di$manure, "farmyard manure", ifelse(di$compost, "compost", "unknown")))
	di$OM_type[which(!di$OM_used)] <- "none"
	di$residue_prevcrop_used <- c(TRUE, FALSE)[ifelse(residue %in% 1:2, residue, NA)]
	pest <- as.numeric(substr(rp1, 192, 192))
	di$biocide_used <- c(TRUE, FALSE)[ifelse(pest %in% 1:2, pest, NA)]
	di$insecticide_used <- as.numeric(substr(rp1, 193, 194)) > 0
	di$fungicide_used <- as.numeric(substr(rp1, 196, 197)) > 0
	di$herbicide_used <- as.numeric(substr(rp1, 199, 200)) > 0
	i <- which(!di$biocide_used)
	di$insecticide_used[i] <- di$fungicide_used[i] <- di$herbicide_used[i] <- FALSE

	# amounts of urea, DAP, NPK and mixed fertilizer in kg or sacks of 5, 10, 25 and 50 kg. The weight of a tiya and tas is not known; 99 is missing
	qty <- cbind(as.numeric(substr(rp1, 180, 181)), as.numeric(substr(rp1, 183, 184)), as.numeric(substr(rp1, 186, 187)), as.numeric(substr(rp1, 189, 190)))
	unit <- cbind(as.numeric(substr(rp1, 182, 182)), as.numeric(substr(rp1, 185, 185)), as.numeric(substr(rp1, 188, 188)), as.numeric(substr(rp1, 191, 191)))
	used <- ifelse(qty > 0, 1, 2)
	used[which(as.numeric(substr(rp1, 179, 179)) == 2), ] <- 2
	kg <- qty * c(1, 5, 10, 25, 50, NA, NA)[ifelse(unit %in% 1:7, unit, NA)]
	kg[which(qty == 99)] <- NA
	kg[which(used == 2)] <- 0
	di$fert_kg <- rowSums(kg)
	di$fertilizer_used <- rowSums(used == 1) > 0
	products <- c("urea", "DAP", "NPK", "mixed")
	di$fertilizer_type <- apply(used == 1, 1, function(i) paste(products[which(i)], collapse = ";"))
	di$fertilizer_type[which(!di$fertilizer_used)] <- "none"
	di$fertilizer_type[is.na(di$fertilizer_used)] <- NA
	# NPK is 15-15-15. The composition of mixed fertilizer is not known
	mix <- ifelse(kg[, 4] == 0, 0, NA)
	di$N_kg <- kg[, 1] * 0.46 + kg[, 2] * 0.18 + kg[, 3] * 0.15 + mix
	di$P_kg <- kg[, 2] * 0.201 + kg[, 3] * 0.0655 + mix
	di$K_kg <- kg[, 3] * 0.1245 + mix
	di <- di[, setdiff(names(di), c("manure", "compost", "animal", "tractor"))]

### combine
	d <- merge(d, dh, by = c(key, "code"), all = TRUE)
	d <- merge(d, dp, by = key, all.x = TRUE)
	d <- merge(d, dp2, by = key, all.x = TRUE)
	d <- merge(d, di, by = key, all.x = TRUE)

	i <- match(d$code, crops$code)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$part[i]
	d$other[which(is.na(d$other) | d$other == "")] <- d$other_h[which(is.na(d$other) | d$other == "")]
	i <- match(d$other, others$name)
	j <- which(d$code == 48 & !is.na(i))
	d$crop[j] <- others$crop[i[j]]
	d$yield_part[j] <- others$part[i[j]]

	# the other crops on the plot
	pkey <- do.call(paste, d[, key])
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
	pkey <- pkey[!is.na(d$crop)]
	d <- d[!is.na(d$crop), ]

### areas and values per ha
	plot_m2 <- ifelse(!is.na(d$gps2), d$gps2, ifelse(!is.na(d$gps1), d$gps1, d$farmer_m2))
	crop_m2 <- d$crop_m2
	crop_m2[which(crop_m2 <= 0 | crop_m2 >= 999998)] <- NA
	# only the area of the crop is known
	plot_m2[is.na(plot_m2)] <- crop_m2[is.na(plot_m2)]
	d$field_size <- plot_m2 / 10000
	# share of the plot that was planted with the crop. Mixed crops usually have the area of the whole plot
	d$intercrop_fraction <- crop_m2 / plot_m2
	d$intercrop_fraction[which(d$intercrop_fraction > 0.95)] <- 1
	# one or two digits missing (e.g. 2355 for a plot of 23550 m2)
	d$intercrop_fraction[which(abs(d$intercrop_fraction / 0.1 - 1) < 0.02 | abs(d$intercrop_fraction / 0.01 - 1) < 0.02)] <- 1
	d$intercrop_fraction[is.na(d$intercrop_fraction) & !is.na(plot_m2)] <- 1
	area <- d$field_size * d$intercrop_fraction
	# the two areas do not fit
	area[which(d$intercrop_fraction < 0.05)] <- NA
	# pure stands of several harvested crops on one plot, without the area of each crop
	n <- tapply(d$harvested %in% TRUE, pkey, sum)
	i <- which(!d$intercropped & n[pkey] > 1 & d$intercrop_fraction == 1)
	d$intercrop_fraction[i] <- area[i] <- NA
	# no values per ha for areas smaller than 0.005 ha (50 m2)
	area[which(area < 0.005)] <- NA
	field_ha <- d$field_size
	field_ha[which(field_ha < 0.005)] <- NA

	d$yield <- d$kg / area
	# the number of trees is not known
	d$yield[d$crop %in% c("mango", "lemon", "date")] <- NA
	high <- ifelse(d$yield_part %in% c("grain", "seed", "flowers", "bolls") | (d$yield_part %in% "leaves" & d$crop != "cabbage"), 10000, 100000)
	d$yield[which(d$yield > high | d$yield < 1)] <- NA
	# crops that were lost completely
	d$yield[which(d$lost)] <- 0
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
	# centroid of the department (GADM 4.1), with the distance to its boundary as uncertainty
	geo <- data.frame(
		dept = c(
			11, 12, 13, 21, 22, 23, 31, 32, 33, 34,
			35, 41, 42, 43, 44, 45, 46, 51, 52, 53,
			54, 55, 56, 57, 58, 61, 62, 63, 64, 65,
			66, 71, 72, 73, 74, 75, 81, 82, 83, 84,
			85
		),
		adm1 = c(
			"Agadez", "Agadez", "Agadez", "Diffa", "Diffa", "Diffa", "Dosso", "Dosso", "Dosso", "Dosso",
			"Dosso", "Maradi", "Maradi", "Maradi", "Maradi", "Maradi", "Maradi", "Tahoua", "Tahoua", "Tahoua",
			"Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tahoua", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry", "Tillabéry",
			"Tillabéry", "Zinder", "Zinder", "Zinder", "Zinder", "Zinder", "Niamey", "Niamey", "Niamey", "Niamey",
			"Niamey"
		),
		adm2 = c(
			"Tchighozerine", "Arlit", "Bilma", "Diffa", "Maïné-Soroa", "N'Guigmi", "Dosso", "Boboye", "Dogon-Doutchi", "Gaya",
			"Loga", "Madarounfa", "Aguié", "Dakoro", "Groumdji", "Mayahi", "Tessaoua", "Tahoua", NA, "Bkonni",
			"Bouza", "Illéla", "Keita", "Madaoua", "Tchin-Tabarade", "Tillabéry", "Filingué", "Kollo", "Ouallam", "Say",
			"Téra", "Mirriah", "Gouré", "Magaria", "Matameye", "Tanout", "Niamey", "Niamey", "Niamey", "Niamey",
			"Niamey"
		),
		longitude = c(
			7.6922, 8.8783, 13.1509, 12.724, 11.5792, 13.4421, 3.2773, 2.8134, 4.0614, 3.5167,
			3.4617, 7.1509, 7.7448, 6.9855, 6.8531, 7.6201, 8.1835, 4.9509, 5.2273, 5.1304,
			6.0967, 4.9696, 5.9891, 6.1082, 5.1438, 1.3592, 3.4041, 2.2983, 2.2353, 1.8819,
			0.853, 9.136, 10.7934, 9.2322, 8.5108, 8.6257, 2.1275, 2.1275, 2.1275, 2.1275,
			2.1275
		),
		latitude = c(
			17.2341, 19.8193, 20.3965, 13.5638, 13.7348, 16.2479, 12.8766, 12.9558, 13.7276, 12.3006,
			13.5654, 13.2717, 13.4776, 14.6176, 13.6434, 14.1189, 13.8793, 14.8424, 15.7767, 13.9597,
			14.4399, 14.335, 14.7958, 14.0055, 16.3761, 14.5835, 14.5895, 13.4782, 14.6937, 12.9363,
			14.1962, 13.8978, 15.3217, 13.1306, 13.4075, 15.0725, 13.5308, 13.5308, 13.5308, 13.5308,
			13.5308
		),
		geo_uncertainty = c(
			421294, 411540, 434556, 101178, 108059, 297043, 85867, 78922, 118749, 71702,
			53324, 49995, 48779, 110673, 68391, 61296, 73828, 90262, 337498, 76008,
			64459, 90825, 72990, 56339, 271904, 99296, 132733, 110303, 110585, 127830,
			110558, 102340, 272247, 99948, 37015, 161482, 17659, 17659, 17659, 17659,
			17659
		),
		geo_source = c(rep("GADM 4.1, adm2", 18), "GADM 4.1, adm1", rep("GADM 4.1, adm2", 22))
	)
	dl <- data.frame(
		cluster = as.numeric(substr(rhh, 7, 9)),
		household = as.numeric(substr(rhh, 10, 11)),
		dept = as.numeric(substr(rhh, 48, 49)),
		interview_date = paste0("20", substr(rhh, 82, 83), "-", formatC(as.numeric(substr(rhh, 81, 81)), width = 2, flag = "0"), "-", formatC(as.numeric(substr(rhh, 79, 80)), width = 2, flag = "0"))
	)
	d <- merge(d, dl, by = c("cluster", "household"), all.x = TRUE)
	# households that are not in the household file. Clusters are in one department
	i <- which(is.na(d$dept))
	d$dept[i] <- dl$dept[match(d$cluster[i], dl$cluster)]
	dgv <- data.frame(
		cluster = as.numeric(substr(rgv, 1, 3)),
		household = as.numeric(substr(rgv, 4, 5)),
		elevation = as.numeric(substr(rgv, 59, 62))
	)
	d <- merge(d, dgv, by = c("cluster", "household"), all.x = TRUE)
	# coordinates of the clusters, in whole degrees
	i <- match(d$cluster, as.numeric(substr(rea, 1, 3)))
	d$ea_lat <- as.numeric(substr(rea, 4, 16))[i]
	d$ea_lon <- as.numeric(substr(rea, 17, 30))[i]
	i <- match(d$dept, geo$dept)
	d$adm1 <- geo$adm1[i]
	d$adm2 <- geo$adm2[i]
	d$longitude <- geo$longitude[i]
	d$latitude <- geo$latitude[i]
	d$geo_uncertainty <- geo$geo_uncertainty[i]
	d$geo_source <- geo$geo_source[i]
	d$geo_from_source <- FALSE
	# the survey coordinates are more precise for large departments. These clusters are outside Niger
	outside <- c(28, 29, 32, 33, 35, 38, 39, 42, 43, 47, 48, 55, 56, 57, 68, 84, 153, 172, 176, 178)
	i <- which(d$geo_uncertainty > 80000 & !is.na(d$ea_lon) & !(d$cluster %in% outside))
	d$longitude[i] <- d$ea_lon[i]
	d$latitude[i] <- d$ea_lat[i]
	d$geo_uncertainty[i] <- 80000
	d$geo_source[i] <- "cluster coordinates of the survey"
	d$geo_from_source[i] <- TRUE

	d$hhid <- paste(d$cluster, d$household, sep = "_")
	d$plot_id <- d$field_id <- paste(d$field, d$parcel, sep = "_")
	d$trial_id <- "1"
	d$country <- "Niger"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2011L
	d$currency <- "XOF"

	d <- d[, setdiff(names(d), c("cluster", "household", "field", "parcel", "code", "other", "other_h", "mixed", "several", "harvested", "lost", "crop_m2", "farmer_m2", "gps1", "gps2", "kg", "fert_kg", "N_kg", "P_kg", "K_kg", "dept", "ea_lon", "ea_lat"))]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

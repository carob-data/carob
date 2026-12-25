# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fertilizer_type: mixed

## NEW VARIABLES
# slope_class (character): slope of the field as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
National Survey on Household Living Conditions and Agriculture 2014, Wave 2 Panel Data

Niger is part of the Living Standards Measurement Study - Integrated Surveys on Agriculture (LSMS-ISA) program. This program has developed a household level survey with a view to enhancing our knowledge of agriculture in Sub-Saharan Africa, in particular, its role in poverty reduction and the techniques for promoting efficiency and innovation in this sector. To achieve this objective, an innovative model for agricultural data collection in this region will need to be developed and implemented. To this end, activities conducted in the future will be supported by four main pillars - a multisectoral framework, institutional integration, analytical capacity building, and active dissemination.

-  First, agricultural statistical data collection must be part of an expanded and multisectoral framework that goes beyond the rural area. This will facilitate generation of the data needed to formulate effective agricultural policies throughout Niger and in the broader framework of the rural economy. 

-  Second, agricultural statistical data collection must be supported by a well-adapted institutional framework suited to fostering collaboration and the integration of data sources. By supporting a multi-pronged approach to data collection, this project seeks to foster intersectoral collaboration and overcome a number of the current institutional constraints. 

-  Third, national capacity building needs to be strengthened in order to enhance the reliability of the data produced and strengthen the link between the producers and users of data. This entails having the capacity to analyze data and to produce appropriate public data sets in a timely manner. The lack of analytical expertise in developing countries perpetuates weak demand for statistical data. 

-  Consequently, the foregoing has a negative impact on the quality and availability of policy-related analyses. Scant dissemination of statistics and available results has compounded this problem. 

In all countries where the LSMS-ISA project will be executed, the process envisioned for data collection will be a national household survey, based on models of LSMS surveys to be conducted every three years for a panel of households. The sampling method to be adopted should ensure the quality of the data, taking into account the depth/complexity of the questionnaire and panel size, while ensuring that samples are representative. 

The main objectives of the ECVM/A are to: 

-  Gauge the progress made with achievement of the Millennium Development Goals (MDGs); 

-  Facilitate the updating of the social indicators used in formulating the policies aimed at improving the living conditions of the population; 

-  Provide data related to several areas that are important to Niger without conducting specific surveys on individual topics ; 

-  Provide data on several important areas for Niger that are not necessarily collected in other more specific surveys.
"

issues <- "
	Yield is 0 for 952 crops without a harvest that were reported as 100% lost (see season_constraint).
	No yield for other harvests that are 0 or missing.
	No yield if the kg per unit is not plausible (484 harvests), e.g. a 100 kg sack of 1 kg.
	No yield for bunches of cowpea, groundnut and other pulses (157); they are not threshed.
	No yield for several pure crops on one plot without their own area (140 records).
	Yields set to NA: 38 that are too high and 29 below 1 kg/ha (limits in the notes).
	Many yields are very low (709 of 1 to 10 kg/ha), mostly of mixed cowpea and sorghum.
	The amount of fertilizer is not known for 1,068 of 2,123 records; the weight of a tiya and a sachet is not given.
	The part of roselle that was harvested is not known (leaves, calyces or seeds).
	The code 'insects, birds' for the cause of losses is stored as pests.
	This round has no coordinates. Those of the first round (doi:10.48529/bp16-s524) are in whole degrees.
"

notes <- "
	One record for each crop on each plot (parcel of a field) in the rainy season of 2014.
	Crops, areas and inputs are from the first visit; harvests are from the second visit.
	field_size is the plot: GPS area (second visit, else first), else the farmer's estimate (2,221 records).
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
	intercrop_fraction is below 0.95 for 2,027 records with a smaller crop area. Areas that miss a digit were set to the plot.
	Households that did not move have the same hhid as in 2011 (extension 0).
	Harvest is from July 2014 to March 2015. expected_yield is for harvests that were not finished.
	Names of 'other' crops were used where they are clear (e.g. malohiya is jute mallow); 4 records without a crop were removed.
	NOT PROCESSED: seed amounts, amounts of pesticides and manure, stocks and use of the harvest.
	NOT PROCESSED: off-season crops, tree crops, labor, livestock and household sections.
"

	uri <- "doi:10.48529/3xnb-sd96"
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
		data_citation = "Survey and Census Division, National Institute of Statistics. National Survey on Household Living Conditions and Agriculture 2014, Wave 2 Panel Data. World Bank. https://doi.org/10.48529/3xnb-sd96"
	)

	rhh <- read.csv(ff[basename(ff) == "ECVMA2_MS00P1.csv"], fileEncoding = "latin1")
	rp1 <- read.csv(ff[basename(ff) == "ECVMA2_AS1P1.csv"], fileEncoding = "latin1")
	rp2 <- read.csv(ff[basename(ff) == "ECVMA2_AS1P2.csv"], fileEncoding = "latin1")
	rin <- read.csv(ff[basename(ff) == "ECVMA2_AS2AP1.csv"], fileEncoding = "latin1")
	rcr <- read.csv(ff[basename(ff) == "ECVMA2_AS2BP1.csv"], fileEncoding = "latin1")
	rha <- read.csv(ff[basename(ff) == "ECVMA2_AS2E1P2.csv"], fileEncoding = "latin1")
	rsa <- read.csv(ff[basename(ff) == "ECVMA2_AS2E2P2.csv"], fileEncoding = "latin1")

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
		cluster = rcr$GRAPPE,
		household = rcr$MENAGE,
		extension = rcr$EXTENSION,
		field = rcr$AS01Q01,
		parcel = rcr$AS01Q03,
		code = rcr$AS02BQ06,
		other = tolower(trimws(rcr$AS02BQ05)),
		mixed = rcr$AS02BQ07 == 2,
		crop_m2 = rcr$AS02BQ08,
		variety_type = c("local", NA, "improved", NA)[rcr$AS02BQ09],
		planting_date = c(NA, NA, "2014-03", "2014-04", "2014-05", "2014-06", "2014-07", "2014-08")[rcr$AS02BQ11]
	)
	d <- d[!is.na(d$code), ]

### harvest (second visit)
	dh <- data.frame(
		cluster = rha$GRAPPE,
		household = rha$MENAGE,
		extension = rha$EXTENSION,
		field = rha$AS02EQ01,
		parcel = rha$AS02EQ03,
		code = rha$CULTURE,
		other_h = tolower(trimws(rha$AS02EQ05)),
		start = rha$AS02EQ06A,
		end = rha$AS02EQ06B,
		qty = rha$AS02EQ07A,
		unit = rha$AS02EQ07B,
		kg = rha$AS02EQ07C,
		finished = rha$AS02EQ07D,
		left = rha$AS02EQ07E,
		left_unit = rha$AS02EQ07F,
		loss = rha$AS02EQ08,
		percent = rha$AS02EQ09,
		cause = rha$AS02EQ10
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
	# not finished: add what still had to be harvested
	dh$left_kg <- ifelse(dh$left_unit %in% dh$unit & dh$left_unit == dh$unit, dh$left * dh$kg_unit, NA)
	dh$expected_kg <- ifelse(dh$finished == 2 & dh$left > 0, dh$kg + dh$left_kg, NA)
	dh$kg[which(dh$finished != 1)] <- NA
	# last month of the harvest. The second visit was from January to March 2015
	month <- ifelse(dh$end %in% 1:12, dh$end, NA)
	dh$harvest_date <- c("2015-01", "2015-02", "2015-03", NA, NA, NA, "2014-07", "2014-08", "2014-09", "2014-10", "2014-11", "2014-12")[month]
	dh$season_constraint <- c("pests", "disease", "drought", "flood", "theft", "animals", "other", "other")[ifelse(dh$cause %in% 1:8, dh$cause, NA)]
	dh$season_constraint[which(dh$loss == 2)] <- "none"
	dh$harvested <- TRUE
	dh <- dh[, c("cluster", "household", "extension", "field", "parcel", "code", "other_h", "harvested", "lost", "kg", "expected_kg", "harvest_date", "season_constraint")]

### sales, by household and crop
	ds <- data.frame(
		cluster = rsa$GRAPPE,
		household = rsa$MENAGE,
		extension = rsa$EXTENSION,
		code = rsa$AS02EQ110B,
		crop_price = rsa$AS02EQ13 / rsa$AS02EQ12C
	)
	ds$crop_price[which(rsa$AS02EQ12C <= 0 | rsa$AS02EQ12C %in% c(9999, 99999, 999999) | rsa$AS02EQ13 %in% c(9999, 99999, 999999, 9999999))] <- NA
	ds$crop_price[which(ds$crop_price < 20 | ds$crop_price > 5000)] <- NA
	ds <- ds[!is.na(ds$crop_price) & ds$code %in% 1:47, ]
	ds <- ds[!duplicated(ds[, c("cluster", "household", "extension", "code")]), ]

### plots
	dp <- data.frame(
		cluster = rp1$GRAPPE,
		household = rp1$MENAGE,
		extension = rp1$EXTENSION,
		field = rp1$AS01Q01,
		parcel = rp1$AS01Q03,
		farmer_m2 = rp1$AS01Q06,
		gps1 = rp1$AS01Q07,
		field_distance = rp1$AS01Q08,
		land_tenure = c("owned", "shared ownership", "rented in", "pledge", "used free of charge", "other")[ifelse(rp1$AS01Q14 %in% 1:6, rp1$AS01Q14, NA)],
		soil_texture = c("sand", "silt", "clay")[ifelse(rp1$AS01Q23 %in% 1:3, rp1$AS01Q23, NA)],
		landscape_position = c("hill", "plain", "slope", "slope", "valley")[ifelse(rp1$AS01Q24 %in% 1:5, rp1$AS01Q24, NA)],
		slope_class = c(NA, "flat", "gentle slope", "steep slope", NA)[ifelse(rp1$AS01Q24 %in% 1:5, rp1$AS01Q24, NA)],
		irrigation_source = c("river", "groundwater", "groundwater", "dam", "none", "unknown")[ifelse(rp1$AS01Q31 %in% 1:6, rp1$AS01Q31, NA)],
		irrigation_lifting = c("gravity", "motorized pump", "manual")[ifelse(rp1$AS01Q32 %in% 1:3, rp1$AS01Q32, NA)]
	)
	dp$irrigated <- dp$irrigation_source != "none"
	# another source of water, but no irrigation in the rainy season
	i <- which(rp1$AS01Q33A == 0)
	dp$irrigated[i] <- FALSE
	dp$irrigation_source[i] <- "none"
	dp$irrigation_lifting[i] <- NA
	dp$field_distance[which(dp$field_distance >= 99)] <- NA
	# areas are in m2; 0, 999 and 999999 are missing values
	for (v in c("farmer_m2", "gps1")) dp[[v]][which(dp[[v]] <= 0 | dp[[v]] %in% c(999, 9999, 99999) | dp[[v]] >= 999998)] <- NA
	key <- c("cluster", "household", "extension", "field", "parcel")

	dp2 <- data.frame(
		cluster = rp2$GRAPPE,
		household = rp2$MENAGE,
		extension = rp2$EXTENSION,
		field = rp2$AS01Q01,
		parcel = rp2$AS01Q03,
		gps2 = rp2$AS01Q07
	)
	dp2$gps2[which(dp2$gps2 <= 0 | dp2$gps2 %in% c(999, 9999, 99999) | dp2$gps2 >= 999998)] <- NA
	dp2 <- dp2[!is.na(dp2$gps2) & !is.na(dp2$field), ]
	dp2 <- dp2[!duplicated(dp2[, key]), ]

### inputs
	di <- data.frame(
		cluster = rin$GRAPPE,
		household = rin$MENAGE,
		extension = rin$EXTENSION,
		field = rin$AS01Q01,
		parcel = rin$AS01Q03,
		manure = c(TRUE, FALSE)[ifelse(rin$AS02AQ06A %in% 1:2, rin$AS02AQ06A, NA)],
		compost = c(TRUE, FALSE)[ifelse(rin$AS02AQ07A %in% 1:2, rin$AS02AQ07A, NA)],
		residue_prevcrop_used = c(TRUE, FALSE)[ifelse(rin$AS02AQ08 %in% 1:2, rin$AS02AQ08, NA)],
		insecticide_used = c(TRUE, FALSE)[ifelse(rin$AS02AQ13A %in% 1:2, rin$AS02AQ13A, NA)],
		fungicide_used = c(TRUE, FALSE)[ifelse(rin$AS02AQ14A %in% 1:2, rin$AS02AQ14A, NA)],
		herbicide_used = c(TRUE, FALSE)[ifelse(rin$AS02AQ15A %in% 1:2, rin$AS02AQ15A, NA)],
		animal = c(TRUE, FALSE)[ifelse(rin$AS02AQ25 %in% 1:2, rin$AS02AQ25, NA)],
		tractor = c(TRUE, FALSE)[ifelse(rin$AS02AQ27 %in% 1:2, rin$AS02AQ27, NA)]
	)
	di$OM_used <- di$manure | di$compost
	di$OM_type <- ifelse(di$manure & di$compost, "farmyard manure;compost", ifelse(di$manure, "farmyard manure", ifelse(di$compost, "compost", "none")))
	di$land_prep_traction <- ifelse(di$animal & di$tractor, "animal;tractor", ifelse(di$animal, "animal", ifelse(di$tractor, "tractor", "manual")))

	# kg of urea, DAP, NPK and mixed fertilizer. The weight of the units tiya and sachet is not known; 99 is missing
	used <- cbind(rin$AS02AQ09A, rin$AS02AQ10A, rin$AS02AQ11A, rin$AS02AQ12A)
	kg <- cbind(rin$AS02AQ09B, rin$AS02AQ10B, rin$AS02AQ11B, rin$AS02AQ12B)
	unit <- cbind(rin$AS02AQ09C, rin$AS02AQ10C, rin$AS02AQ11C, rin$AS02AQ12C)
	kg[which(unit != 1 | is.na(unit) | kg <= 0 | kg == 99)] <- NA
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
	d <- merge(d, ds, by = c("cluster", "household", "extension", "code"), all.x = TRUE)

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
	d$expected_yield <- d$expected_kg / area
	# the number of trees is not known
	d$yield[d$crop %in% c("mango", "lemon", "date")] <- NA
	high <- ifelse(d$yield_part %in% c("grain", "seed", "flowers", "bolls") | (d$yield_part %in% "leaves" & d$crop != "cabbage"), 10000, 100000)
	d$yield[which(d$yield > high | d$yield < 1)] <- NA
	d$expected_yield[which(d$expected_yield > high | d$expected_yield < 1)] <- NA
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
	d$planting_date[which(d$planting_date > d$harvest_date)] <- NA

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
	# coordinates of the clusters 1 to 270 in the first round of the panel (2011, doi:10.48529/bp16-s524), in whole degrees
	ea <- data.frame(
		cluster = 1:270,
		latitude = c(
			17, 17, 17, 17, 19, 19, 19, 16, 16, 16, 16, 18, 17, 16, 17, 17, 17, 16, 17, 17, 17, 17, 18, 17, 18,
			18, 17, 13, 13, 14, 14, 13, 13, 14, 13, 14, 14, 13, 13, 14, 14, 13, 13, 14, 16, 15, 15, 15, 15, 14,
			13, 13, 13, 14, 12, 12, 12, 13, 13, 13, 13, 14, 14, 13, 13, 13, 13, 12, 13, 14, 14, 14, 14, 13, 14,
			13, 14, 14, 13, 14, 14, 14, 13, 13, 14, 14, 14, 13, 14, 14, 14, 14, 14, 14, 13, 14, 14, 14, 14, 14,
			14, 14, 14, 14, 14, 14, 15, 15, 15, 15, 14, 14, 14, 14, 15, 14, 14, 14, 14, 14, 14, 14, 15, 14, 14,
			15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 14, 14, 14, 14, 15, 14, 13, 14, 13, 14, 14, 14, 14, 14, 14,
			14, 14, 14, 15, 14, 14, 14, 15, 15, 15, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 13, 13, 14, 14, 14,
			13, 13, 13, 13, 14, 14, 14, 14, 14, 15, 15, 14, 14, 15, 14, 14, 15, 14, 14, 14, 14, 14, 14, 14, 14,
			14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14,
			14, 14, 14, 13, 13, 13, 13, 14, 13, 14, 14, 14, 14, 14, 13, 13, 13, 14, 14, 13, 14, 14, 14, 14, 14,
			14, 14, 14, 14, 13, 13, 13, 13, 13, 14, 13, 13, 13, 13, 13, 13, 13, 13, 14, 14
		),
		longitude = c(
			8, 8, 8, 8, 7, 7, 7, 8, 8, 7, 8, 8, 8, 7, 8, 8, 7, 7, 6, 9, 8, 8, 9, 8, 8, 9, 8, 13, 13, 13, 13,
			13, 12, 12, 12, 12, 13, 13, 13, 11, 11, 11, 11, 11, 13, 13, 14, 14, 13, 13, 3, 3, 3, 4, 3, 3, 3, 3,
			3, 3, 3, 3, 4, 4, 4, 4, 4, 4, 4, 3, 3, 3, 4, 3, 3, 3, 7, 7, 7, 7, 7, 7, 7, 8, 7, 8, 8, 7, 8, 8, 7,
			7, 6, 7, 7, 8, 7, 8, 7, 8, 8, 7, 8, 8, 8, 8, 5, 5, 5, 5, 5, 5, 5, 5, 6, 6, 5, 5, 6, 6, 5, 5, 6, 6,
			6, 5, 5, 5, 5, 6, 5, 6, 6, 6, 5, 1, 3, 2, 1, 1, 3, 3, 2, 2, 1, 1, 1, 3, 3, 3, 2, 2, 0, 3, 3, 4, 3,
			2, 2, 2, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 9, 8, 9, 8, 9, 8, 9, 10, 9, 9, 10, 9, 10, 10, 9, 9, 9, 9, 8,
			10, 11, 9, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2,
			2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2,
			2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2
		)
	)
	# ddmmyyyy; the day can have one digit
	day <- formatC(rhh$MS00Q03A, width = 8, flag = "0", format = "d")
	dl <- data.frame(
		cluster = rhh$GRAPPE,
		household = rhh$MENAGE,
		extension = rhh$EXTENSION,
		dept = rhh$MS00Q11,
		interview_date = paste(substr(day, 5, 8), substr(day, 3, 4), substr(day, 1, 2), sep = "-")
	)
	d <- merge(d, dl, by = c("cluster", "household", "extension"), all.x = TRUE)
	i <- match(d$cluster, ea$cluster)
	d$ea_lon <- ea$longitude[i]
	d$ea_lat <- ea$latitude[i]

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
	i <- which(d$extension == 0 & d$geo_uncertainty > 80000 & !is.na(d$ea_lon) & !(d$cluster %in% outside))
	d$longitude[i] <- d$ea_lon[i]
	d$latitude[i] <- d$ea_lat[i]
	d$geo_uncertainty[i] <- 80000
	d$geo_source[i] <- "doi:10.48529/bp16-s524"
	d$geo_from_source[i] <- TRUE

	d$hhid <- ifelse(d$extension == 0, paste(d$cluster, d$household, sep = "_"), paste(d$cluster, d$household, d$extension, sep = "_"))
	d$plot_id <- d$field_id <- paste(d$field, d$parcel, sep = "_")
	d$trial_id <- "1"
	d$country <- "Niger"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2014L
	d$currency <- "XOF"

	d <- d[, setdiff(names(d), c("cluster", "household", "extension", "field", "parcel", "code", "other", "other_h", "mixed", "several", "harvested", "lost", "crop_m2", "farmer_m2", "gps1", "gps2", "kg", "expected_kg", "fert_kg", "N_kg", "P_kg", "K_kg", "dept", "ea_lon", "ea_lat"))]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

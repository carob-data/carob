# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_id: identifier of the plant
# ratoon_number: crop cycle (0 = planted crop, 1 = first ratoon, ...)
# NPK_per_plant, KCl_per_plant: fertilizer product given to each plant, g/month
# sucker_height: height of the sucker of the next cycle, cm
# bunch_weight: fresh weight of the bunch, kg/plant
# hands_per_bunch, fingers_per_bunch: number of hands and of fingers of the bunch
# finger_diameter, finger_girth, finger_length: middle finger of the second hand, cm
# leaf_number: number of leaves emitted
# green_leaf_number: number of living leaves
# leaf_position: which leaf was measured ("first", "last", "third last")
# leaf_length, leaf_width: size of that leaf, cm
# stem_girth_50, stem_girth_100: girth of the pseudostem at 50 and 100 cm above the corm, cm
# sigatoka_lesions_leaf4, sigatoka_lesions_leaf5, sigatoka_lesions_leaf6: black sigatoka lesions on the fourth to sixth leaf
# youngest_leaf_necrotic: rank of the youngest leaf with necrotic tissue
# weevil_index: Villardebo index of weevil galleries in the corm, 0-100
# weevil_index_new: Villardebo index for new galleries only, 0-100


carob_script <- function(path) {

"
Essai agronomique fertilisation et irrigation de 8 variétés de bananiers plantain en Côte d'Ivoire, 2023 - 2025

Essai agronomique visant à déterminer les variétés les plus adaptées aux conditions de culture du producteur. Données de croissance, de rendement et de dégâts de charançons (Villardebo) de 8 variétés de bananiers plantain sur deux cycles de culture. Cet essai inclus 3 modalités de fertilisation azoté et 2 modalités d'irrigation.

An agronomic trial designed to identify the varieties best suited to the grower's cultivation conditions. Data on growth, yield, and weevil damage (Villardebo) for 8 plantain varieties over two growing cycles. This trial included 3 nitrogen fertilization treatments and 2 irrigation treatments.
"

issues <- "
	Plant density is not reported, so that bunch weight cannot be converted to yield per ha.
	NPK grade is not reported: N, P and K rates are unknown. Treatment \"0\" received KCl but no N and P.
	391 bunches of the first cycle and 149 of the second cycle have a weight but no harvest date.
	Three finger girths of cycle 1 (22 to 23 cm) are high for a finger of 3 to 3.6 cm diameter.
"

notes <- "
	Each record is a plant in a crop cycle. Plots have 2 plants of a variety; rep is the ridge.
	Finger grade is said to be in cm but is in mm (median 42); converted to cm. Code 99 is missing data.
	Cycle 2: the column finger girth has the grade (30-55 mm) for all but 12 plants; moved to finger_diameter.
	NPK was given each month (0, 25 or 75 g/plant), KCl each month from the fifth month (100, 85 or 50 g/plant).
	Plants of cycle 2 and 3 are suckers of the planted crop; planting_date is that of the first cycle.
	First leaf of 132 plants appeared before the planting date; these dates are removed.
	The number of black sigatoka lesions was counted once, in the week of 2023-12-01.
	19 plants without any data died; they are not included.
	Missing: yield, plant_density, N_fertilizer, P_fertilizer, K_fertilizer.

	NOT PROCESSED: name of the observer; cycle 1 rank of the sixth leaf.
"

	uri <- "doi:10.18167/DVN1/H081K2"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = NA,
		project = "B2A",
		design = "irrigation x fertilizer x variety; 12 ridges per irrigation and fertilizer treatment",
		data_type = "on-farm experiment",
		treatment_vars = "variety;irrigated;NPK_per_plant;KCl_per_plant",
		response_vars = "bunch_weight;plant_height;SPAD;weevil_index",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "INoVar_Dataverse.csv"]
	r <- read.csv(f, sep=";", dec=",", na.strings=c("NA", "", " "), check.names=FALSE)
	names(r) <- trimws(gsub("\\s+", " ", names(r)))

	## d0: plants
	fert <- as.character(r$fertilisation)
	d0 <- data.frame(
		trial_id = "Akoupe-Zeudji_2023",
		plant_id = r$`Unique ID per banana tree`,
		plot_id = paste(r$irrigation, fert, r$`Ridge number`, r$`Plantain variety`, sep="_"),
		rep = r$`Ridge number`,
		variety = c(BA="Batard", BE="Big Ebanga", BC="Blanche Créole", CE="Curare Enano", DH="Dominico Harton",
			MP="MP1", MB="Mbouroukou 3", OR="Orishele")[r$`Plantain variety`],
		irrigated = r$irrigation == "Ir",
		fertilizer_type = ifelse(fert == "0", "KCl", "NPK;KCl"),
		NPK_per_plant = c("0"=0, M=25, P=75)[fert],
		KCl_per_plant = c("0"=100, M=85, P=50)[fert],
		N_fertilizer = ifelse(fert == "0", 0, NA),
		P_fertilizer = ifelse(fert == "0", 0, NA),
		planting_date = r$`Plantation date`
	)
	d0$treatment <- paste(d0$variety, ifelse(d0$irrigated, "irrigated", "rainfed"), fert, sep="; ")

	## d1, d2: harvest data of cycle 1 and 2
	d1 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 0L,
		flowering_date = r$`Cycle 1 flowering date`,
		harvest_date = r$`Cycle 1 date of harvest`,
		plant_height = r$`Cycle 1 height of plantain tree at flowering`,
		SPAD = r$`Cycle 1 chlorophyll content (SPAD) at flowering`,
		bunch_weight = r$`Cycle 1 weight of the bunch`,
		hands_per_bunch = r$`Cycle 1 number of hands of the bunch`,
		fingers_per_bunch = r$`Cycle 1 number of fingers of the bunch`,
		finger_diameter = r$`Cycle 1 grade of the middle finger of the second hand`,
		finger_girth = r$`Cycle 1 girth of the middle finger of the second hand`,
		finger_length = r$`Cycle 1 length of the middle finger of the second hand`,
		weevil_index = r$`Cycle 1 Villardebo index at harvest`,
		weevil_index_new = r$`Cycle 1 Villardebo index of new galeries at harvest`,
		sigatoka_lesions_leaf4 = r$`Cycle 1 number of black sigatoka lesion of the fourth leaf`,
		sigatoka_lesions_leaf5 = r$`Cycle 1 number of black sigatoka lesion of the fifth leaf`,
		sigatoka_lesions_leaf6 = r$`Cycle 1 number of black sigatoka lesion of the sixth leaf`,
		youngest_leaf_necrotic = r$`Cycle 1 Youngest leave presenting necrotic tissues`
	)
	d2 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 1L,
		flowering_date = r$`Cycle 2 flowering date`,
		harvest_date = r$`Cycle 2 date of harvest`,
		plant_height = r$`Cycle 2 height of plantain tree at flowering`,
		bunch_weight = r$`Cycle 2 weight of the bunch`,
		hands_per_bunch = r$`Cycle 2 number of hands of the bunch`,
		fingers_per_bunch = r$`Cycle 2 number of fingers of the bunch`,
		finger_diameter = r$`Cycle 2 grade of the middle finger of the second hand`,
		finger_girth = r$`Cycle 2 girth of the middle finger of the second hand`,
		finger_length = r$`Cycle 2 length of the middle finger of the second hand`,
		weevil_index = r$`Cycle 2 Villardebo index at harvest`,
		weevil_index_new = r$`Cycle 2 Villardebo index of new galeries at harvest`
	)
	d3 <- data.frame(plant_id = r$`Unique ID per banana tree`, ratoon_number = 2L)

	d <- carobiner::bindr(d1, d2, d3)
	d$finger_diameter[which(d$finger_diameter == 99)] <- NA
	# finger grade in the column for girth
	i <- which(d$finger_girth >= 30)
	d$finger_diameter[i] <- d$finger_girth[i]
	d$finger_girth[i] <- NA
	d$finger_diameter <- d$finger_diameter / 10   # mm to cm

	## long table: growth
	grow1 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 0L,
		growth_stage = "first leaf",
		date = r$`Cycle 1 apparition date of the first leaf`,
		leaf_position = "first",
		leaf_length = r$`Cycle 1 length of first leaf after planting`,
		leaf_width = r$`Cycle 1 width of first leaf after planting`
	)
	grow1$date[which(grow1$date < r$`Plantation date`)] <- NA
	flow1 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 0L,
		growth_stage = "flowering",
		date = r$`Cycle 1 flowering date`,
		stem_girth_50 = r$`Cycle 1 pseudostem girth 50cm above corm at flowering`,
		stem_girth_100 = r$`Cycle 1 pseudostem girth 100cm above corm at flowering`,
		leaf_number = r$`Cycle 1 number of emitted leaves at flowering`,
		green_leaf_number = r$`Cycle 1 number of leaving leaves at flowering`
	)
	flow2 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 1L,
		growth_stage = "flowering",
		date = r$`Cycle 2 flowering date`,
		stem_girth_50 = r$`Cycle 2 pseudostem girth 50cm above corm at flowering`,
		stem_girth_100 = r$`Cycle 2 pseudostem girth 100cm above corm at flowering`,
		leaf_number = r$`Cycle 2 number of emitted leaves at flowering`,
		green_leaf_number = r$`Cycle 2 number of living leaves at flowering`
	)
	harv1 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 0L,
		growth_stage = "harvest",
		date = r$`Cycle 1 date of harvest`,
		green_leaf_number = r$`Cycle 1 number of leaving leaves at harvest`,
		leaf_position = "last",
		leaf_length = r$`Cycle 1 length of the last emitted leaf`,
		leaf_width = r$`Cycle 1 width of the last emitted leaf`
	)
	harv2 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 1L,
		growth_stage = "harvest",
		date = r$`Cycle 2 date of harvest`,
		green_leaf_number = r$`Cycle 2 number of leaving leaves at harvest`,
		leaf_position = "last",
		leaf_length = r$`Cycle 2 length of the last emitted leaf`,
		leaf_width = r$`Cycle 2 width of the last emitted leaf`
	)
	third1 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 0L,
		growth_stage = "harvest",
		date = r$`Cycle 1 date of harvest`,
		leaf_position = "third last",
		leaf_length = r$`Cycle 1 length of the third-last emitted leaf`,
		leaf_width = r$`Cycle 1 width of the third-last emitted leaf`
	)
	third2 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 1L,
		growth_stage = "harvest",
		date = r$`Cycle 2 date of harvest`,
		leaf_position = "third last",
		leaf_length = r$`Cycle 2 length of the third-last emitted leaf`,
		leaf_width = r$`Cycle 2 width of the third-last emitted leaf`
	)
	# suckers of the next cycle, measured for the first time around the harvest of the previous cycle
	suck2 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 1L,
		growth_stage = "sucker",
		date = r$`Cycle 2 First date of measure for cycle 2`,
		sucker_height = r$`Cycle 2 heigth at measuring date`,
		stem_girth_50 = r$`Cycle 2 pseudostem girth 50cm above corm at measuring date`,
		stem_girth_100 = r$`Cycle 2 pseudostem girth 100cm above corm at measuring date`,
		leaf_number = r$`Cycle 2 number of emitted leaves at measuring date`
	)
	suck3 <- data.frame(
		plant_id = r$`Unique ID per banana tree`,
		ratoon_number = 2L,
		growth_stage = "sucker",
		date = r$`Cycle 3 First date of measure for cycle 2`,
		sucker_height = r$`Cycle 3 heigth at measuring date`,
		stem_girth_50 = r$`Cycle 3 pseudostem girth 50cm above corm at measuring date`,
		stem_girth_100 = r$`Cycle 3 pseudostem girth 100cm above corm at measuring date`,
		leaf_number = r$`Cycle 3 number of emitted leaves at measuring date`
	)
	long <- carobiner::bindr(grow1, flow1, flow2, harv1, harv2, third1, third2, suck2, suck3)
	long <- long[rowSums(!is.na(long[, c("stem_girth_50", "stem_girth_100", "leaf_number", "green_leaf_number", "leaf_length", "leaf_width", "sucker_height")])) > 0, ]
	# a girth of 0 is a sucker that is shorter than 50 or 100 cm
	long$stem_girth_50[which(long$stem_girth_50 == 0)] <- NA
	long$stem_girth_100[which(long$stem_girth_100 == 0)] <- NA

	## keep the plant cycles with data
	used <- rowSums(!is.na(d[, -(1:2)])) > 0 | paste(d$plant_id, d$ratoon_number) %in% paste(long$plant_id, long$ratoon_number)
	d <- merge(d0, d[used, ], by="plant_id")
	d <- d[order(d$ratoon_number, d$plant_id), ]
	d$record_id <- seq_len(nrow(d))
	long <- merge(d[, c("record_id", "trial_id", "plot_id", "plant_id", "ratoon_number")], long, by=c("plant_id", "ratoon_number"))
	long$plant_id <- long$ratoon_number <- NULL

	d$country <- "Côte d'Ivoire"
	d$adm1 <- "Abidjan"
	d$location <- "Akoupé-Zeudji"
	d$longitude <- -4.150
	d$latitude <- 5.483
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 5000
	d$crop <- "plantain"
	d$yield_part <- "fruit"
	d$fertilizer_used <- TRUE
	d$disease <- ifelse(is.na(d$sigatoka_lesions_leaf6), NA, "black leaf streak")
	d$pest_species <- ifelse(is.na(d$weevil_index), NA, "Cosmopolites sordidus")
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}

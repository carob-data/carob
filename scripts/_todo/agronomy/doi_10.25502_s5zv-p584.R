# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_survival_class: percentage of plants that survived, in classes (0-25%, 25-50%, 50-75%, 75-100%)
# plants_per_hill: number of plants per planting hole
# staking_method: how the beans are staked (single stakes, tripods)
# stake_density: number of stakes per ha
# stake_length: average length of the stakes (cm)
# plants_per_stake: average number of plants per stake
# slope_class: slope of the field (flat, moderate, steep)
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa focal adapt trial - Uganda, 2015, season I climbing bean

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	There are no yields here. The harvest weights of 80 of these farms are in gzyt-ks92 (same hhid).
	The amount of fertilizer is not given.
	The variety and the inputs of the control plots are not given.
"

notes <- "
	First questionnaire of the climbing bean trial; related_to gives the second one, with the harvest weights. The key is hhid.
	The farm ids are written as in gzyt-ks92: FB_ADAP_UG_KAB_035 for KAB035, and KAB for UGKAB.
	Farms have a plot with the N2Africa package (variety with or without fertilizer), and some have their own beans or a control plot.
	24 farms did not plant the package and were removed.
	KAN307 and BEAN_388 have the same record twice; one was kept.
	Country ethiopia and nigeria, and district Kampala, are errors: the villages are in Kapchorwa.
	Stakes were counted on 2 x 2 m.
	Variety names: white seeds with black stripes or spots (Mazongoto) are NABE 12C. If only the color is known, that is used.
	Fertilizer is 'none' if the farmer did not get it (KAN307) or used it elsewhere (KAN329, KAN326, BEAN_313).
	Plot area of KAN343 (14.56 m2) is computed from the width and length (69.56 m2). Area of the own plot of BEAN_94 is in m2, not acre.
	Soil depth is the average of three points, measured to 50 cm; 50 is 50 cm or more.
	Plant spacing below 5 or above 100 cm was removed.
	Coordinates have one decimal. Three farms without coordinates have the median of the district.
	Livestock is in the long table.
	NOT PROCESSED
	experiment.csv: own bean plots for which only the species and variety are given (55 farms), reasons and opinions, staking material, crops two seasons ago
	labour_income_and_assets.csv: income ranking, wealth class
	nutrition.csv: months with food shortage
	production.csv, production_constraints.csv: only have farm ids
"

	uri <- "doi:10.25502/s5zv-p584"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;fertilizer_type;stake_density",
		response_vars = "plant_survival_class",
		related_to = "agronomy:doi_10.25502_gzyt-ks92",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "experiment.csv"]
	f2 <- ff[basename(ff) == "general.csv"]
	f3 <- ff[basename(ff) == "land_crops_and_livestock.csv"]
	f4 <- ff[basename(ff) == "labour_income_and_assets.csv"]

	# plots
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# household
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# farm size and livestock
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# hired labour
	r4 <- read.csv(f4, na.strings = c("", "NA"))

	# did not plant, or the same record twice
	r1 <- r1[r1$did_you_plant_the_n2africa_legume == "y" & !duplicated(r1$farm_id), ]

	d1 <- data.frame(
		id = r2$id,
		country = "Uganda",
		adm1 = carobiner::replace_values(r2$lga_district_woreda, c("Kapchou", "Kampala"), c("Kapchorwa", "Kapchorwa"), must_have = FALSE),
		location = carobiner::fix_name(gsub(" *, *", ", ", r2$sector_ward), "title"),
		sex = carobiner::replace_values(r2$gender_of_farmer, c("f", "m"), c("female", "male")),
		is_head = r2$farmer_hh_head == "y",
		education = carobiner::replace_values(r2$education_hh_head_highest_level, c("primary", "secondary", "post_secondary", "university", "other_edu"),
			c("primary school", "secondary school", "tertiary", "tertiary", "none")),
		hh_child_18 = rowSums(r2[c("no_females_0_16_yrs", "no_males_0_16_yrs")], na.rm = TRUE),
		hh_adult_women = rowSums(r2[c("no_females_17_35_yrs", "no_females_36_60_yrs")], na.rm = TRUE),
		hh_adult_men = rowSums(r2[c("no_males_17_35_yrs", "no_males_36_60_yrs")], na.rm = TRUE),
		hh_elders = rowSums(r2[c("no_females_over_60_yrs", "no_males_over_60_yrs")], na.rm = TRUE),
		hh_size = r2$no_hh_members,
		interview_date = as.character(as.Date(r2$date_hhsurvey_1.date, "%m/%d/%Y"))
	)
	# age of the head of the household
	d1$age <- ifelse(d1$is_head, r2$hh_head_age.years, NA)
	d1[is.na(d1$hh_size), c("hh_child_18", "hh_adult_women", "hh_adult_men", "hh_elders")] <- NA

	d2 <- data.frame(
		id = r3$id,
		# acre
		farmland = r3$farm_size * 0.4047
	)
	d3 <- data.frame(
		id = r4$id,
		hired_labour = r4$hired_labour != "never"
	)

	prevcrop <- paste(r1$crop_1_previous_season, ifelse(is.na(r1$other_crops_previous_season), "", r1$other_crops_previous_season))
	prevcrop <- gsub("irish_potato", "potato", gsub("bush_bean|climbing_bean", "common_bean", gsub("other", "unknown", tolower(trimws(prevcrop)))))
	prevcrop <- sapply(strsplit(prevcrop, " "), \(i) paste(unique(i), collapse = ";"))
	prevcrop <- gsub("_", " ", prevcrop)
	d4 <- data.frame(
		id = r1$id,
		hhid = gsub("(KAB|KAN)([0-9])", "\\1_\\2", gsub("UG_UG", "UG_", r1$farm_id)),
		latitude = r1$gps_latitude_fld.decimal_degrees,
		longitude = r1$gps_longitude_fld.decimal_degrees,
		elevation = r1$gps_altitude_fld.m,
		slope_class = r1$slope_of_the_field,
		land_tenure = gsub("_", " ", r1$ownership_of_n2africa_field),
		soil_quality = carobiner::replace_values(r1$farmer_perception_of_soil_fertility_in_n2africa_field, "good", "fertile"),
		soil_quality_relative = r1$relative_fertility_n2africa_field,
		soil_drainage = carobiner::replace_values(r1$tdrainage_n2africa_field, c("good", "moderate", "poor"),
			c("well drained", "moderately well drained", "poorly drained")),
		soil_depth = rowMeans(r1[grep("^soil_depth_up", names(r1))]),
		previous_crop = ifelse(is.na(r1$crop_1_previous_season), NA, prevcrop),
		previous_fertilizer_type = gsub("None", "none", r1$type_of_mineral_fertilizer_used_previous_season),
		previous_OM_type = carobiner::replace_values(r1$type_of_organic_fertilizer_used_previous_season,
			c("None", "Farmyard_manure", "Crop_residues", "Other"), c("none", "farmyard manure", "crop residues", "unknown"))
	)

	x <- tolower(r1$legume_variety)
	white <- grepl("whit", x) & grepl("black", x)
	variety <- ifelse(grepl("12|mazongoto", x) | white, "NABE 12C",
		ifelse(grepl("26", x), "NABE 26C",
		ifelse(grepl("nyiramuhondo", x), "Nyiramuhondo",
		ifelse(grepl("kabale pink", x), "Kabale pink long",
		ifelse(grepl("yellow", x), "yellow (iron-rich)",
		ifelse(grepl("gr[ea]y|brown", x) & !grepl("^red per", x), "grey (iron-rich)",
		ifelse(grepl("red", x), "red",
		ifelse(grepl("white", x), "white", "iron-rich"))))))))
	fert <- gsub("None", "none", gsub("other", "unknown", r1$mineral_fertilizer_type))
	fert[r1$farm_id %in% c("FB_ADAP_UG_KAN307", "FB_ADAP_UG_KAN329", "FB_ADAP_UG_KAN326", "FB_ADAP_UG_BEAN_313")] <- "none"
	x <- tolower(r1$other_practices_n2a_plot)
	fert[grepl("npk", x)] <- "NPK"
	area <- r1$area_of_n2africa_plot.m2
	i <- r1$farm_id == "FB_ADAP_UG_KAN343"
	area[i] <- r1$width_of_n2africa_plot.m[i] * r1$length_of_n2africa_plot.m[i]
	n2 <- data.frame(
		id = r1$id,
		plot_id = "N2Africa",
		treatment = "N2Africa package",
		variety = variety,
		variety_type = "climbing",
		fertilizer_type = fert,
		OM_used = grepl("manur", x),
		plot_area = area,
		intercrops = ifelse(r1$intercropping_n2a_plot == "y", r1$with_which_crops_did_the_farmer_intercrop_n2a_plot, "none"),
		planting_method = ifelse(r1$row_planting_n2a_plot == "y", "line sowing", NA),
		row_spacing = r1$row_spacing_n2africa_plot.cm,
		plant_spacing = r1$plant_spacing_n2africa_plot.cm,
		plants_per_hill = r1$number_of_plants_per_hole_n2africa_plot,
		staking_method = tolower(gsub("_", " ", r1$which_staking_method_did_the_farmer_use_n2a_plot)),
		stake_density = r1$number_of_stakes_on_2x2_m_n2africa_plot * 2500,
		stake_length = rowMeans(r1[grep("^length_stake.*n2africa", names(r1))], na.rm = TRUE),
		plants_per_stake = rowMeans(r1[grep("^number_of_plants_per_stake_n2africa", names(r1))], na.rm = TRUE),
		plant_survival_class = r1$plant_survival_n2africa_plot
	)

	x <- r1$which_legume_variety_did_the_farmer_plant
	variety <- ifelse(grepl("know|sure|colou?red", x), NA,
		ifelse(grepl("Attawa and", x), "Attawa;NABE 12C",
		ifelse(grepl("Kabweseri and", x), "Kabweseri;Kadifa",
		ifelse(grepl("Local", x), "local (white)",
		ifelse(grepl("Nabe 12", x), "NABE 12C", gsub("Mubana", "Mubano", x))))))
	x <- tolower(r1$other_practices_own_legume_plot)
	area <- r1$area_of_own_legume_plot
	i <- which(r1$unit_of_own_legume_plot_area == "acre" & area < 10)
	area[i] <- area[i] * 4047
	own <- data.frame(
		id = r1$id,
		plot_id = "own",
		treatment = "farmer practice",
		variety = variety,
		variety_type = gsub("_bean", "", r1$which_legume_species_did_the_farmer_plant),
		fertilizer_type = ifelse(grepl("dap", x), "DAP", ifelse(grepl("npk", x), "NPK", NA)),
		OM_used = grepl("manur", x),
		plot_area = area,
		intercrops = ifelse(r1$intercropping_own_legume_plot == "y", r1$with_which_crops_did_the_farmer_intercrop_own_legume_plot, "none"),
		planting_method = ifelse(r1$row_planting_own_legume_plot == "y", "line sowing", NA),
		row_spacing = r1$row_spacing_own_legume_plot_cm.cm,
		plant_spacing = r1$plant_spacing_own_legume_plot_cm.cm,
		plants_per_hill = r1$number_of_plants_per_hole_own_legume_plot,
		staking_method = tolower(gsub("_", " ", r1$which_staking_method_did_the_farmer_use_own_legume_plot)),
		stake_density = r1$number_of_stakes_on_2x2_m_own_legume_plot * 2500,
		stake_length = rowMeans(r1[grep("^length_stake.*own", names(r1))], na.rm = TRUE),
		plants_per_stake = rowMeans(r1[grep("^number_of_plants_per_stake_own", names(r1))], na.rm = TRUE),
		plant_survival_class = r1$plant_survival_own_legume_plot
	)
	own <- own[!is.na(own$plant_survival_class), ]

	control <- data.frame(
		id = r1$id,
		plot_id = "control",
		treatment = "control",
		plot_area = r1$area_of_control_plot.m,
		plant_survival_class = r1$plant_survival_control_plot
	)
	control <- control[!is.na(control$plant_survival_class), ]

	d <- carobiner::bindr(n2, own, control)
	d <- merge(d, d4, by = "id", all.x = TRUE)
	d <- merge(d, d1, by = "id", all.x = TRUE)
	d <- merge(d, d2, by = "id", all.x = TRUE)
	d <- merge(d, d3, by = "id", all.x = TRUE)

	# livestock (long table)
	x <- c(cattle = "no_cattle", goat = "no_goats", pig = "no_pigs", poultry = "no_poutry", donkey = "no_donkey")
	dlong <- lapply(names(x), \(i) data.frame(id = r3$id, animal = i, heads = r3[[x[i]]]))
	dlong <- do.call(rbind, dlong)
	dlong <- merge(dlong[!is.na(dlong$heads), ], unique(d[c("id", "hhid")]), by = "id")
	d$id <- dlong$id <- NULL

	d$intercrops <- gsub("_", " ", gsub(" ", ";", gsub("bush_bean", "common_bean", gsub("other", "unknown", tolower(d$intercrops)))))
	d$OM_type <- ifelse(d$OM_used, "farmyard manure", NA)
	d$row_spacing[which(d$row_spacing == 0)] <- NA
	d$plant_spacing[which(d$plant_spacing < 5 | d$plant_spacing > 100)] <- NA
	for (i in c("stake_length", "plants_per_stake")) d[[i]][is.nan(d[[i]])] <- NA

	d$fertilizer_used <- d$fertilizer_type != "none"
	# the amounts of DAP, TSP and NPK are not known
	d$N_fertilizer <- ifelse(d$fertilizer_type %in% c("none", "TSP"), 0, NA)
	d$P_fertilizer <- ifelse(d$fertilizer_type %in% "none", 0, NA)
	d$K_fertilizer <- ifelse(d$fertilizer_type %in% c("none", "TSP", "DAP"), 0, NA)

	d$geo_from_source <- !is.na(d$latitude)
	d$geo_uncertainty <- ifelse(d$geo_from_source, 8000, 20000)
	d$geo_source <- ifelse(d$geo_from_source, NA, "median of the farms in the same district")
	x <- aggregate(d[c("latitude", "longitude")], d["adm1"], \(i) median(i, na.rm = TRUE))
	i <- which(is.na(d$latitude))
	k <- match(d$adm1[i], x$adm1)
	d$latitude[i] <- x$latitude[k]
	d$longitude[i] <- x$longitude[k]

	d$crop <- "common bean"
	d$season <- "first"
	d$planting_date <- "2015"
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

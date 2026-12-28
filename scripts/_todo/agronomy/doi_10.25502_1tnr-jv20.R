# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farmer_group_member: is the farmer a member of a farmer group?
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Rwanda, 2011

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The grade of the NPK fertilizer is not given (17-17-17 is common in Rwanda); N, P and K are missing.
"

notes <- "
	Each farm has three plots of 60 m2 with bush bean and cassava: no NPK, NPK, and NPK with cassava at 200x50 cm.
	Season 2011B (planted in March 2011) is the second season.
	There is one record for each crop; the two crops of a plot share plot_id and the inputs.
	Bean weights are for unshelled grain (pods). Cassava weights are taken as fresh roots.
	One farm harvested beans on one plot only (yield 0 on the others); one farm on none (yield missing).
	Weights of stover and numbers of plants of zero were not recorded and are missing.
	The organic input is called synthetic for one plot; the type is unknown.
	The amount of compost is missing for three plots (zero in the source).
	The ratings compare the plot with the own practice of the farmer: not improved at all, improved, well improved.
	There are no coordinates; these are estimates for the sectors.
	The number of goats and sheep is one figure. Livestock is in the long table.
	NOT PROCESSED
	a_farmer_group.csv: names of the farmer groups
	a_general.csv: area under groundnut, beans, soybean and cowpea, the unit is not clear
	b_info_site_1.csv: walking time from the homestead; b_info_site_2.csv: crops and inputs two seasons ago
	g_visits_farmer.csv, g_visits_officer.csv: dates of visits and remarks
	c_use_of_package_3.csv, c_use_of_package_5.csv: no inoculant and no crop protection was used
"

	uri <- "doi:10.25502/1tnr-jv20"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "treatment;fertilizer_type;row_spacing;plant_spacing",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_livestock.csv"]
	f3 <- ff[basename(ff) == "b_info_site_1.csv"]
	f4 <- ff[basename(ff) == "b_info_site_2.csv"]
	f5 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f6 <- ff[basename(ff) == "c_use_of_package_2.csv"]
	f7 <- ff[basename(ff) == "c_use_of_package_4.csv"]
	f8 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f9 <- ff[basename(ff) == "e_harvest.csv"]
	f10 <- ff[basename(ff) == "f_treatments.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# number of animals
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# site
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# plot size (m2)
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# crops, varieties and inputs by plot
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# dates, one row per activity
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# harvested area (m2) and weights (kg) by plot
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# rating of the plots by the farmer
	r10 <- read.csv(f10, na.strings = c("", "NA"))

	d1 <- data.frame(
		hhid = r1$farm_id,
		season = carobiner::replace_values(gsub("^20[0-9]*", "", r1$season), c("A", "B"), c("first", "second"), must_have = FALSE),
		country = r1$country,
		adm1 = "Eastern",
		adm2 = r1$district,
		adm3 = r1$sector_ward,
		location = carobiner::fix_name(r1$vilage, "title"),
		elevation = r1$gps_altitude,
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		farmland = ifelse(r1$farm_size > 0, r1$farm_size, NA),
		farmer_group_member = r1$farmer_member_of_group == "Y"
	)

	geo <- data.frame(
		adm3 = c("Nyamirama", "Rukara"),
		latitude = c(-1.9500, -1.8000),
		longitude = c(30.5333, 30.5000)
	)
	d1 <- merge(d1, geo, by = "adm3", all.x = TRUE)

	d3 <- data.frame(
		hhid = r3$farm_id,
		land_tenure = tolower(r3$owner_trial_plot),
		landscape_position = tolower(gsub("^On ", "", r3$location_plot)),
		soil_quality = tolower(r3$perception_fert_soil_farmer),
		soil_type = tolower(trimws(r3$local_name_soil))
	)
	d3$landscape_position[which(d3$landscape_position == "hiltop")] <- "hilltop"

	# previous season
	x <- tolower(cbind(r4$main_crop_last_season, r4$second_crop_last_season, r4$third_crop_last_season))
	x[] <- carobiner::replace_values(c(x),
		c("beans", "soybeans", "groundnuts", "irish potatoes", "irish potaotes", "sweet potatoes", "peas"),
		c("common bean", "soybean", "groundnut", "potato", "potato", "sweetpotato", "pea"), must_have = FALSE)
	y <- tolower(r4$type_organic_fert_last_season)
	d4 <- data.frame(
		hhid = r4$farm_id,
		previous_crop = apply(x, 1, \(i) paste(unique(i[!is.na(i)]), collapse = ";")),
		previous_fertilizer_type = gsub("\\+Urea", ";urea", r4$type_synth_fert_last_season),
		previous_OM_type = ifelse(is.na(y), NA, gsub("^;|;$", "", paste0(ifelse(grepl("compost", y), "compost", ""), ";", ifelse(grepl("far[a-z]*yard", y), "farmyard manure", ""))))
	)
	d4$previous_crop[d4$previous_crop == ""] <- NA

	om <- tolower(r6$organic_fert_type)
	om <- ifelse(grepl("compost.*far", om), "compost;farmyard manure", ifelse(grepl("compost", om), "compost",
		ifelse(grepl("^far", om), "farmyard manure", ifelse(is.na(om), "none", "unknown"))))
	# an amount without a type
	om[om == "none" & r6$organic_fert_amount > 0] <- "unknown"

	d6 <- data.frame(
		hhid = r6$farm_id,
		plot_id = as.character(r6$plot_no),
		crop = r6$crop_1,
		variety = r6$variety_1,
		crop_2 = r6$crop_2,
		variety_2 = r6$variety_2,
		inoculated = r6$inoculant_used == "Y",
		OM_used = om != "none",
		OM_type = om,
		OM_kg = ifelse(om != "none" & r6$organic_fert_amount == 0, NA, r6$organic_fert_amount),
		fertilizer_used = r6$mineral_fert_amount > 0,
		fertilizer_type = ifelse(is.na(r6$mineral_fert_type), "none", r6$mineral_fert_type),
		fert_kg = r6$mineral_fert_amount
	)

	d7 <- data.frame(
		hhid = r7$farm_id,
		plot_id = as.character(r7$plot_no),
		row_spacing = r7$crop_1_spacing_row_to_row,
		plant_spacing = r7$crop_1_spacing_plant_to_plant,
		germination_class = r7$crop_1_germination,
		row_spacing_2 = r7$crop_2_spacing_row_to_row,
		plant_spacing_2 = r7$crop_2_spacing_plant_to_plant,
		germination_class_2 = r7$crop_2_germination,
		planting_method = "line sowing"
	)
	d7[d7 == 0] <- NA

	# dates; zero is used for missing days, months and years
	r8$date <- ifelse(r8$yyyy == 0, NA, ifelse(r8$mm == 0, r8$yyyy,
		ifelse(r8$dd == 0, sprintf("%d-%02d", r8$yyyy, r8$mm), sprintf("%d-%02d-%02d", r8$yyyy, r8$mm, r8$dd))))
	# the beans of two farms have a harvest date in June 2012, that should be 2011; January 2012 is not clear
	i <- r8$activity == "Date of harvest of beans"
	r8$date[i] <- carobiner::replace_values(r8$date[i], c("2012-06-26", "2012-06-20", "2012-01-28"), c("2011-06-26", "2011-06-20", NA))
	dp <- data.frame(hhid = r8$farm_id, planting_date = r8$date)[r8$activity == "Date of planting", ]
	do <- data.frame(hhid = r8$farm_id, OM_date = r8$date)[r8$activity == "Date of organic manure application", ]
	df <- data.frame(hhid = r8$farm_id, fertilizer_date = r8$date)[r8$activity == "Date of mineral fertiliser application", ]
	dhc <- data.frame(hhid = r8$farm_id, harvest_date_2 = r8$date)[r8$activity == "Date of harvest of cassava", ]
	dhb <- data.frame(hhid = r8$farm_id, harvest_date = r8$date)[r8$activity == "Date of harvest of beans", ]

	w <- r8[grepl("weeding", r8$activity) & !is.na(r8$date), ]
	dw <- aggregate(list(weeding_dates = w$date), list(hhid = w$farm_id), \(i) paste(sort(unique(i)), collapse = ";"))
	n <- aggregate(list(weeding_times = w$activity), list(hhid = w$farm_id), length)
	dw <- merge(dw, n, by = "hhid")

	d9 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		plot_area = r9$crop_1_area_harvested,
		grain = r9$crop_1_weight_grain,
		stover = r9$crop_1_weight_stover,
		plants = r9$crop_1_plants_no,
		unshelled = r9$crop_1_grain_unshelled,
		grain_2 = r9$crop_2_weight_grain,
		stover_2 = r9$crop_2_weight_stover,
		plants_2 = r9$crop_2_plants_no
	)

	d10 <- data.frame(
		hhid = r10$farm_id,
		plot_id = as.character(r10$plot_no),
		rating_labour = tolower(r10$labour),
		rating_weeds = tolower(r10$weediness),
		rating_pests = tolower(r10$diseases_pests),
		rating_yield = tolower(r10$yield)
	)

	# livestock (long table)
	dlong <- data.frame(
		hhid = r2$farm_id,
		animal = tolower(gsub("No. of ", "", r2$livestock)),
		heads = r2$no
	)
	dlong$animal <- carobiner::replace_values(dlong$animal,
		c("goats and sheep", "pigs", "rabbits", "ducks", "bees"),
		c("goat;sheep", "pig", "rabbit", "duck", "bee"), must_have = FALSE)

	d <- merge(d6, d7, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "plot_id"), all.x = TRUE)

	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d3, d4, dp, do, df, dw, dhb, dhc))

	d$crop <- carobiner::replace_values(d$crop, "bush bean", "common bean")
	d$variety_type <- ifelse(d$crop == "common bean", "bush", NA)

	d$treatment <- ifelse(d$plot_id == "1", "no NPK, cassava 100x100 cm",
		ifelse(d$plot_id == "2", "NPK, cassava 100x100 cm", "NPK, cassava 200x50 cm"))

	perha <- 10000 / d$plot_area
	d$OM_amount <- d$OM_kg * perha
	d$fertilizer_amount <- d$fert_kg * perha
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date[which(!d$OM_used)] <- NA

	# the grade of the NPK is not known
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_type == "NPK", NA, 0)

	# zero is a failed harvest if other plots of the farm have a harvest of that crop, otherwise it is missing
	d$grain[which(ave(d$grain, d$hhid, FUN = \(i) max(c(0, i), na.rm = TRUE)) == 0)] <- NA
	d$grain_2[which(ave(d$grain_2, d$hhid, FUN = \(i) max(c(0, i), na.rm = TRUE)) == 0)] <- NA

	# stover and plant numbers were mostly not recorded (zero)
	d$stover[which(d$stover == 0)] <- NA
	d$stover_2[which(d$stover_2 == 0)] <- NA
	d$plants[which(d$plants == 0)] <- NA
	d$plants_2[which(d$plants_2 == 0)] <- NA

	# one row for each crop
	d$intercrops <- d$crop_2
	d$yield <- d$grain * perha
	d$fwy_residue <- d$stover * perha
	d$plant_density <- d$plants * perha
	d$yield_part <- ifelse(d$unshelled == "Y", "pod", "seed")
	x <- d
	x$intercrops <- d$crop
	x$crop <- d$crop_2
	x$variety <- d$variety_2
	x$variety_type <- NA
	x$yield <- d$grain_2 * perha
	x$fwy_residue <- d$stover_2 * perha
	x$plant_density <- d$plants_2 * perha
	x$yield_part <- ifelse(x$crop == "cassava", "roots", "grain")
	x$row_spacing <- d$row_spacing_2
	x$plant_spacing <- d$plant_spacing_2
	x$germination_class <- d$germination_class_2
	x$harvest_date <- d$harvest_date_2
	d <- rbind(d, x)
	d$intercropped <- TRUE
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$yield_part[is.na(d$yield)] <- NA
	d[c("crop_2", "variety_2", "OM_kg", "fert_kg", "grain", "grain_2", "stover", "stover_2", "plants", "plants_2", "unshelled",
		"row_spacing_2", "plant_spacing_2", "germination_class_2", "harvest_date_2")] <- NULL

	d$trial_id <- d$hhid
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "LLM memory"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

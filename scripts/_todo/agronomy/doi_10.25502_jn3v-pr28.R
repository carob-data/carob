# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Rwanda, 2012, I

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The harvested area is 36 m2 for 339 of the 357 plots, also where the plot size is smaller (9 to 30 m2) or larger.
	Six soybean plots have variety Casilida, that is the name of a bush bean variety.
	The soil table has Mg values up to 132 cmol/kg, that is impossible; these may be available P.
"

notes <- "
	Each farm has three plots: bean with DAP, bean without fertilizer, and maize with DAP; with exceptions on some farms.
	Season 2012A (planted in September and October 2011) is the first season.
	Yield and inputs are per harvested area (36 m2), also for plots that are said to be smaller (84 plots).
	Their weights and fertilizer amounts are the same as those of the plots of 36 m2.
	For plots of 60, 72 and 100 m2 the plot size is used; the weights of the plots of 100 m2 are much higher.
	Yields above 6 t/ha for bush bean and above 12 t/ha for maize were set to missing.
	Zero harvests were kept if the farmer harvested another plot; all plots of two farms are zero and set to missing.
	Some plots have DAP and urea with one amount (N and P are missing), or an amount without a type.
	SP_RW_BR096 plot 3 has a harvest but no crop; it was removed.
	Harvest dates of soybean are not given. Impossible harvest dates were removed.
	The ratings compare the plot with the own practice of the farmer: not improved at all, little improved, well improved.
	There are no coordinates; these are estimates for the two districts.
	NOT PROCESSED
	b_info_site_2.csv: crops and inputs two seasons ago
	h_soil_data.csv: Mg (not possible); the other columns have no data
	The tables on livestock, farmer groups and visits have no data.
"

	uri <- "doi:10.25502/jn3v-pr28"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "treatment;crop;fertilizer_type;fertilizer_amount",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "h_soil_data.csv"]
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
	# soil analysis by farm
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
		adm1 = "Northern",
		adm2 = r1$district,
		adm3 = NA,
		location = carobiner::fix_name(r1$vilage, "title"),
		elevation = r1$gps_altitude,
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		farmland = ifelse(r1$farm_size > 0, r1$farm_size, NA),
		farmer_group_member = r1$farmer_member_of_group == "Y"
	)

	# sector and cell; Rwaza is in Musanze district
	x <- strsplit(tolower(r1$sector_ward), "[/,]")
	d1$location <- gsub(" ?[,<] ?", ", ", d1$location)
	d1$adm3 <- carobiner::fix_name(trimws(sapply(x, \(i) i[1])), "title")
	geo <- data.frame(
		adm2 = c("Burera", "Gakenke"),
		latitude = c(-1.4833, -1.7000),
		longitude = c(29.8333, 29.7833)
	)
	d1 <- merge(d1, geo, by = "adm2", all.x = TRUE)

	d3 <- data.frame(
		hhid = r3$farm_id,
		land_tenure = tolower(r3$owner_trial_plot)
	)

	# previous season
	x <- tolower(cbind(r4$main_crop_last_season, r4$second_crop_last_season))
	x[] <- carobiner::replace_values(c(x), c("beans", "bean"), c("common bean", "common bean"))
	d4 <- data.frame(
		hhid = r4$farm_id,
		previous_crop = apply(x, 1, \(i) paste(unique(i[!is.na(i)]), collapse = ";")),
		previous_fertilizer_type = gsub(",urea", ";urea", gsub("UREA", "urea", r4$type_synth_fert_last_season)),
		previous_OM_type = ifelse(is.na(r4$type_organic_fert_last_season), NA, "farmyard manure")
	)

	d5 <- data.frame(hhid = r5$farm_id, plot_size = r5$plot_size)

	v <- tolower(trimws(r6$variety_1))
	v[which(v == "kasilida")] <- "casilida"
	v[grep("isengi$|isenyi$", v)] <- "nyiragisenyi"
	v[which(v %in% c("umutuku", "nyiramutuku"))] <- "mutuku"
	d6 <- data.frame(
		hhid = r6$farm_id,
		plot_id = as.character(r6$plot_no),
		crop = gsub("bush bean|climbing bean", "common bean", r6$crop_1),
		variety_type = ifelse(grepl("bean$", r6$crop_1) & r6$crop_1 != "soybean", gsub(" bean", "", r6$crop_1), NA),
		variety = gsub(",", ";", carobiner::fix_name(v, "title")),
		inoculated = r6$inoculant_used == "Y",
		OM_used = !is.na(r6$organic_fert_type),
		OM_type = ifelse(is.na(r6$organic_fert_type), "none", ifelse(r6$organic_fert_type == "compost manure", "compost", "farmyard manure")),
		OM_kg = ifelse(!is.na(r6$organic_fert_type) & r6$organic_fert_amount == 0, NA, r6$organic_fert_amount),
		fertilizer_type = gsub(",", ";", gsub("UREA|Urea", "urea", r6$mineral_fert_type)),
		fert_kg = r6$mineral_fert_amount
	)
	d6$fertilizer_type[is.na(d6$fertilizer_type)] <- ifelse(d6$fert_kg[is.na(d6$fertilizer_type)] > 0, "unknown", "none")
	d6$fertilizer_used <- d6$fertilizer_type != "none"
	d6$fert_kg[d6$fertilizer_used & d6$fert_kg == 0] <- NA

	d7 <- data.frame(
		hhid = r7$farm_id,
		plot_id = as.character(r7$plot_no),
		row_spacing = ifelse(r7$crop_1_spacing_row_to_row > 1, r7$crop_1_spacing_row_to_row, NA),
		plant_spacing = ifelse(r7$crop_1_spacing_plant_to_plant > 0, r7$crop_1_spacing_plant_to_plant, NA),
		germination_class = r7$crop_1_germination,
		planting_method = "line sowing"
	)

	# dates; zero is used for missing days, months and years
	r8$date <- ifelse(r8$yyyy == 0, NA, ifelse(r8$mm == 0, r8$yyyy,
		ifelse(r8$dd == 0, sprintf("%d-%02d", r8$yyyy, r8$mm), sprintf("%d-%02d-%02d", r8$yyyy, r8$mm, r8$dd))))
	dp <- data.frame(hhid = r8$farm_id, planting_date = r8$date)[r8$activity == "Date of planting", ]
	do <- data.frame(hhid = r8$farm_id, OM_date = r8$date)[r8$activity == "Date of organic manure application", ]
	df <- data.frame(hhid = r8$farm_id, fertilizer_date = r8$date)[r8$activity == "Date of mineral fertiliser application", ]
	dhb <- data.frame(hhid = r8$farm_id, harvest_bean = r8$date)[r8$activity == "Date of harvest of bush beans", ]
	dhm <- data.frame(hhid = r8$farm_id, harvest_maize = r8$date)[r8$activity == "Date of harvest of maize", ]

	w <- r8[grepl("weeding", r8$activity) & !is.na(r8$date), ]
	dw <- aggregate(list(weeding_dates = w$date), list(hhid = w$farm_id), \(i) paste(sort(unique(i)), collapse = ";"))
	n <- aggregate(list(weeding_times = w$activity), list(hhid = w$farm_id), length)
	dw <- merge(dw, n, by = "hhid")

	d9 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		harvested = r9$crop_1_area_harvested,
		grain = r9$crop_1_weight_grain
	)

	d10 <- data.frame(
		hhid = r10$farm_id,
		plot_id = as.character(r10$plot_no),
		rating_labour = tolower(r10$labour),
		rating_weeds = tolower(r10$weediness),
		rating_pests = tolower(r10$diseases_pests),
		rating_yield = tolower(r10$yield)
	)

	d2 <- data.frame(
		hhid = r2$farm_id,
		soil_pH = r2$ph,
		soil_SOC = r2$oc.perc,
		# % to mg/kg
		soil_N_total = r2$n.perc * 10000,
		soil_sand = r2$sand.perc,
		soil_silt = r2$silt.perc,
		soil_clay = r2$clay.perc
	)

	d <- merge(d6, d7, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d3, d4, d5, dp, do, df, dw, dhb, dhm, d2))

	d$treatment <- ifelse(d$crop == "common bean", "bean", d$crop)
	d$treatment <- paste(d$treatment, ifelse(d$fertilizer_used, "with", "without"), "fertilizer")
	d$intercrops <- "none"
	d$intercropped <- FALSE

	d$harvest_date <- ifelse(d$crop == "maize", d$harvest_maize, ifelse(d$crop == "common bean", d$harvest_bean, NA))
	days <- as.numeric(as.Date(d$harvest_date, "%Y-%m-%d") - as.Date(d$planting_date, "%Y-%m-%d"))
	d$harvest_date[which(days < 60 | days > 215)] <- NA

	# the harvested area is 36 m2 for nearly all plots. The weights and the fertilizer amounts of plots
	# that are said to be smaller are the same as those of the plots of 36 m2, those of larger plots are higher
	d$plot_area <- ifelse(d$plot_size > 36, d$plot_size, d$harvested)
	perha <- 10000 / d$plot_area

	# zero is a failed harvest if other plots of the farm have a harvest, otherwise it is missing
	d$grain[which(ave(d$grain, d$hhid, FUN = \(i) max(c(0, i), na.rm = TRUE)) == 0)] <- NA
	d$yield <- d$grain * perha
	# impossible
	d$yield[which((d$crop == "common bean" & d$yield > 6000) | (d$crop == "maize" & d$yield > 12000))] <- NA
	d$yield_part <- ifelse(is.na(d$yield), NA, ifelse(d$crop == "maize", "grain", "seed"))
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d$OM_amount <- d$OM_kg * perha
	d$fertilizer_amount <- d$fert_kg * perha
	# DAP has 18% N and 20.1% P; urea has 46% N. The share of the two is not known if both are used
	d$N_fertilizer <- d$fertilizer_amount * unname(c(none = 0, DAP = 0.18, urea = 0.46)[d$fertilizer_type])
	d$P_fertilizer <- d$fertilizer_amount * unname(c(none = 0, DAP = 0.201, urea = 0)[d$fertilizer_type])
	d$K_fertilizer <- ifelse(d$fertilizer_type == "unknown", NA, 0)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date[which(!d$OM_used)] <- NA
	d[c("plot_size", "harvested", "grain", "OM_kg", "fert_kg", "harvest_bean", "harvest_maize")] <- NULL
	# not recorded
	d$farmer_group_member <- NULL

	d$trial_id <- d$hhid
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000
	d$geo_source <- "LLM memory"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

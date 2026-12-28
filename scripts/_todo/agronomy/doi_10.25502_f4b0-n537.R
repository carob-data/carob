# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# inputs_received: agricultural inputs acquired by the farmer

carob_script <- function(path) {

"
N2Africa farm monitoring - Uganda, 2013, I

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The yields of season 2013B are very low (median about 0.15 t/ha, 1.5 t/ha in 2013A); the reason is not given.
	Two farms used inoculant but the plots are not given; inoculated is missing.
"

notes <- "
	Each farm has four plots of 16 m2: two climbing bean varieties with and without the input tested on that farm.
	The input is TSP, manure, inoculant or a combination. The position of the control plots differs between farms.
	Season 2013A (19 farms, planted in April) is the first season, 2013B (60 farms, planted in September) the second.
	Blank inputs are taken as not used, also for the inoculant.
	Grain weights are in g; plots without weight have 0 kg in the source and are missing.
	The amount of manure is not given for 26 plots. A plot with 0.12 kg of fertilizer without a type is taken as TSP.
	The harvest in January 2013 of five farms was changed to January 2014, and one planting date from May to September.
	The variety is missing for the plots of two farms.
	There are no coordinates; the town of Kapchorwa is used. The altitudes are 1700 to 2100 m.
	The rating other better is taken as worse than the other field. Livestock is in the long table.
	The 19 farms of 2013A are also in doi:10.25502/727k-5319, that dataset was rejected as a duplicate.
	NOT PROCESSED
	f_farmer_assessment.csv: scores 1, 2 and 3, these are not explained; remarks
	a_general.csv: names of the head of the household, legumes grown on other fields
	b_info_site_2.csv: crops and inputs two seasons ago
	g_treatments_n2africa_plot.csv: opinions of the farmers
	a_technician.csv: names of the technicians, there are no dates
"

	uri <- "doi:10.25502/f4b0-n537"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated;OM_type;fertilizer_type;fertilizer_amount",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_family_composition.csv"]
	f3 <- ff[basename(ff) == "a_livestock.csv"]
	f4 <- ff[basename(ff) == "a_inputs.csv"]
	f5 <- ff[basename(ff) == "b_conservation_structure.csv"]
	f6 <- ff[basename(ff) == "b_info_site_1.csv"]
	f7 <- ff[basename(ff) == "b_info_site_2.csv"]
	f8 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f9 <- ff[basename(ff) == "c_use_of_package_2.csv"]
	f10 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f11 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f12 <- ff[basename(ff) == "e_harvest.csv"]
	f13 <- ff[basename(ff) == "f_farmer_assessment.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# family composition
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# number of animals
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# inputs acquired
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# soil conservation structures
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# site
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# variety and inputs by plot
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# chemicals and inoculant by farm
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r10 <- read.csv(f10, na.strings = c("", "NA"))
	# dates
	r11 <- read.csv(f11, na.strings = c("", "NA"))
	# harvested area (m2) and weight by plot
	r12 <- read.csv(f12, na.strings = c("", "NA"))
	# rating of the plots by the farmer
	r13 <- read.csv(f13, na.strings = c("", "NA"))

	d1 <- data.frame(
		hhid = r1$farm_id,
		season = ifelse(grepl("a$", tolower(r1$season)), "first", "second"),
		country = "Uganda",
		adm1 = "Kapchorwa",
		# "Kapchesombe" and "Kaptanya" are sub-counties
		adm3 = carobiner::fix_name(trimws(r1$action_site), "title"),
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		elevation = r1$gps_altitude,
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = tolower(r1$highest_education_household),
		# from acres
		farmland = ifelse(r1$farm_size_acre > 0, r1$farm_size_acre * 0.4047, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	d1$adm3[!(d1$adm3 %in% c("Kapchesombe", "Kaptanya"))] <- NA
	d1$education <- gsub(" *\\(.*", "", gsub("secondery", "secondary", d1$education))
	d1$education[d1$education == "diploma"] <- "tertiary"

	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_child_18 = r2$no_females_0_16_years + r2$no_males_0_16_years,
		hh_adult_women = r2$no_females_17_60_years,
		hh_adult_men = r2$no_males_17_60_years,
		hh_elders = r2$no_females_over_60_years + r2$no_males_over_60_years
	)
	d2$hh_size <- rowSums(d2[, -1])
	d2[which(d2$hh_size == 0), -1] <- NA

	d3 <- data.frame(
		hhid = r6$farm_id,
		land_tenure = tolower(r6$owner_trial_plot),
		soil_quality = tolower(r6$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r6$fertility_n2africa_plot),
		soil_drainage = carobiner::replace_values(r6$soil_drainage, c("Good", "Moderate", "Poor"),
			c("well drained", "moderately well drained", "poorly drained"), must_have = FALSE),
		soil_erosion = r6$signs_of_soil_erosion_plot == "Y",
		has_structure = r6$soil_conservation_structures == "Y"
	)
	x <- aggregate(list(soil_conservation = tolower(r5$conservation_method)), list(hhid = r5$farm_id), \(i) paste(unique(i), collapse = ";"))
	d3 <- merge(d3, x, by = "hhid", all.x = TRUE)
	i <- is.na(d3$soil_conservation)
	d3$soil_conservation[i] <- ifelse(d3$has_structure[i], "unknown", "none")
	d3$has_structure <- NULL
	d3$land_tenure[which(d3$land_tenure == "other (specify)")] <- "other"

	# dates; zero is used for missing days, months and years
	x <- c(land_prep_date = "preperation", planting_date = "planting", OM_date = "organic_fert", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r11$farm_id)
	for (i in names(x)) {
		y <- r11[[paste0("date_", x[i], "_yyyy")]]
		m <- r11[[paste0("date_", x[i], "_mm")]]
		dd <- r11[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(is.na(y) | y == 0, NA, ifelse(is.na(m) | m == 0, y,
			ifelse(is.na(dd) | dd == 0, sprintf("%d-%02d", y, m), sprintf("%d-%02d-%02d", y, m, dd))))
	}
	# planted in the second season (September), weeded in September; harvested in January 2014
	d4$planting_date[d4$planting_date == "2013-05-10"] <- "2013-09-10"
	d4$harvest_date <- gsub("2013-01", "2014-01", d4$harvest_date)
	# only a year, and that is probably wrong too
	d4$harvest_date[d4$harvest_date == "2013"] <- NA
	w <- d4[c("weeding1", "weeding2", "weeding3")]
	d4$weeding_times <- as.integer(rowSums(!is.na(w)))
	d4$weeding_dates <- apply(w, 1, \(i) paste(sort(unique(i[!is.na(i)])), collapse = ";"))
	d4$weeding_dates[d4$weeding_times == 0] <- NA
	d4$weeding_times[d4$weeding_times == 0] <- NA
	d4[c("weeding1", "weeding2", "weeding3")] <- NULL

	x <- tolower(trimws(r7$main_crop_last_season))
	d5 <- data.frame(
		hhid = r7$farm_id,
		previous_crop = carobiner::replace_values(x,
			c("beans", "climbing beans", "cowpeas", "soyabean", "potatoes", "sweet potatoes", "yams", "onions", "vegetables (sukuma wiki)", "vegetables (cabbage)"),
			c("common bean", "common bean", "cowpea", "soybean", "potato", "sweetpotato", "yam", "onion", "kale", "cabbage"), must_have = FALSE)
	)

	# seeds and other inputs
	x <- tolower(r4$input)
	x <- ifelse(grepl("soy", x), "soybean seed", ifelse(grepl("cow ?pea", x), "cowpea seed", ifelse(grepl("bean", x), "common bean seed",
		ifelse(grepl("^bar|^ber", x), "barley seed", ifelse(grepl("ground", x), "groundnut seed", ifelse(grepl("sweet", x), "sweetpotato vines",
		ifelse(grepl("maize|wheat|onion|cabbage|potato", x), paste(gsub(" .*|es$", "", x), "seed"), ifelse(x == "dap", "DAP", "passion fruit plants"))))))))
	d7 <- aggregate(list(inputs_received = x), list(hhid = r4$farm_id), \(i) paste(sort(unique(i)), collapse = ";"))

	d6 <- data.frame(
		hhid = r10$farm_id,
		plot_id = as.character(r10$plot_no),
		row_spacing = r10$crop_1_spacing_row_to_row,
		plant_spacing = r10$crop_1_spacing_plant_to_plant,
		germination_class = r10$crop_1_germination,
		planting_method = "line sowing"
	)

	# inputs that were not used are blank. One plot has 0.12 kg of fertilizer without a type.
	tsp <- as.numeric(gsub("O", "0", r8$min_fertiliser_amount_kg))
	tsp[is.na(tsp)] <- 0
	manure <- !is.na(r8$org_fertilizer_type)
	d8 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		plot_area = r8$plot_size,
		crop = "common bean",
		variety_type = "climbing",
		variety = carobiner::replace_values(r8$variety, c("LOCAL", "NABE12C"), c("Local", "NABE 12C")),
		inoculated = r8$inoculant_used %in% "Y",
		OM_used = manure,
		OM_type = ifelse(manure, "farmyard manure", "none"),
		OM_amount = ifelse(manure, r8$org_fertilizer_amount_kg, 0),
		fertilizer_used = tsp > 0,
		fertilizer_type = ifelse(tsp > 0, "TSP", "none"),
		fertilizer_amount = tsp,
		insecticide_used = r8$chemicals_used == "Y",
		fungicide_used = r8$chemicals_used == "Y"
	)
	# two farms used inoculant, but it is not known on which plots
	i <- r9$farm_id[r9$source_inoculant == "Y"]
	i <- setdiff(i, d8$hhid[d8$inoculated])
	d8$inoculated[d8$hhid %in% i] <- NA

	# Tata Master is mancozeb and metalaxyl
	x <- tolower(r9$brand_chemicals)
	d9 <- data.frame(
		hhid = r9$farm_id,
		insecticide_product = ifelse(grepl("dimethoate", x), "dimethoate", "none"),
		fungicide_product = ifelse(grepl("tata", x), "mancozeb;metalaxyl", "none")
	)

	# weight_grain is in g; weight_kg is that number / 1000, or zero if there is no weight
	d10 <- data.frame(
		hhid = r12$farm_id,
		plot_id = as.character(r12$plot_no),
		area = r12$area_harvested_m2,
		weight = r12$weight_grain / 1000
	)

	# the numbers 1, 2 and 3 are not explained
	x <- data.frame(r13[c("labour", "weediness", "pests_diseases", "yield", "overall")])
	x[] <- lapply(x, \(i) ifelse(grepl("^same", i), "same", ifelse(i == "better", "better", ifelse(grepl("^[0o]ther", tolower(i)), "worse", NA))))
	names(x) <- c("rating_labour", "rating_weeds", "rating_pests", "rating_yield", "rating_overall")
	d11 <- data.frame(hhid = r13$farm_id, plot_id = as.character(r13$plot_no), x)

	# livestock (long table)
	x <- tolower(r3$livestock)
	dlong <- data.frame(
		hhid = r3$farm_id,
		animal = ifelse(grepl("cattle|cow|bull|ox", x), "cattle", ifelse(grepl("goat", x), "goat", ifelse(grepl("sheep|ram", x), "sheep",
			ifelse(grepl("pig", x), "pig", ifelse(grepl("chi[ck]|poultry|fowl|bird", x), "chicken", ifelse(grepl("duck", x), "duck",
			ifelse(grepl("rab", x), "rabbit", ifelse(grepl("donkey", x), "donkey", ifelse(grepl("horse", x), "horse", NA))))))))),
		heads = r3$no
	)
	dlong <- dlong[!is.na(dlong$animal), ]
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	d <- merge(d8, d6, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d11, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d2, d3, d4, d5, d7, d9))

	d$treatment <- paste0(ifelse(d$inoculated %in% TRUE, "+inoculant", ""), ifelse(d$OM_used, "+manure", ""), ifelse(d$fertilizer_used, "+TSP", ""))
	d$treatment <- ifelse(d$treatment == "", "control", gsub("^\\+", "", d$treatment))
	d$treatment[is.na(d$inoculated)] <- NA

	d$OM_amount <- d$OM_amount * 10000 / d$plot_area
	d$fertilizer_amount <- d$fertilizer_amount * 10000 / d$plot_area
	# TSP has 19.23% P and 2% S
	d$N_fertilizer <- 0
	d$P_fertilizer <- d$fertilizer_amount * 0.1923
	d$K_fertilizer <- 0
	d$S_fertilizer <- d$fertilizer_amount * 0.02
	d$insecticide_used[d$insecticide_product == "none"] <- FALSE
	d$fungicide_used[d$fungicide_product == "none"] <- FALSE

	d$yield <- 10000 * d$weight / d$area
	d$yield_part <- ifelse(is.na(d$yield), NA, "seed")
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date[which(!d$OM_used)] <- NA
	d$intercrops <- "none"
	d$weight <- d$area <- NULL

	d$latitude <- 1.4010
	d$longitude <- 34.4504
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "GeoNames"

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
